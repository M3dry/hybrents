const std = @import("std");

const typeset = @import("set.zig");

const Allocator = std.mem.Allocator;

/// for use with .query only
pub const Const = struct {
    C: type,
};

pub const Entity = packed struct(u64) {
    generation: u16,
    id: u48,

    pub const invalid: @This() = .{
        .generation = std.math.maxInt(u16),
        .id = std.math.maxInt(u48),
    };
};

pub fn TypedEntity(comptime components: anytype) type {
    return packed struct(u64) {
        pub const tag = components;

        generation: u16,
        id: u48,

        const Self = @This();

        pub fn fromEntity(e: anytype) Self {
            return .{
                .generation = e.generation,
                .id = e.id,
            };
        }

        pub fn erase(self: *const Self) Entity {
            return .{
                .generation = self.generation,
                .id = self.id,
            };
        }
    };
}

const Component = struct {
    T: type,
    name: ?@EnumLiteral(),
};

pub const WorldBuilder = struct {
    sparse_set_components: []const Component,

    pub fn init() WorldBuilder {
        return .{
            .sparse_set_components = &.{},
        };
    }

    pub fn addComponent(comptime self: *WorldBuilder, comptime ComponentType: type) void {
        for (self.sparse_set_components) |c| {
            if (c.T == ComponentType) @compileError("Duplicate components");
        }

        self.sparse_set_components = self.sparse_set_components ++ &[_]Component{.{
            .T = ComponentType,
            .name = null,
        }};
    }

    pub fn addComponentNamed(comptime self: *WorldBuilder, comptime name: @EnumLiteral(), comptime ComponentType: type) void {
        for (self.sparse_set_components) |c| {
            if (c.name) |c_name| {
                if (c_name == name) @compileError("Duplicate component name");
            }
        }

        self.sparse_set_components = self.sparse_set_components ++ &[_]Component{.{
            .T = ComponentType,
            .name = name,
        }};
    }

    fn resolveName(comptime self: WorldBuilder, comptime component: anytype) struct {type, usize, bool} {
        switch (@typeInfo(@TypeOf(component))) {
            .enum_literal => {
                return for (self.sparse_set_components, 0..) |comp_def, i| {
                    if (comp_def.name) |name| {
                        if (name != component) continue;

                        return .{comp_def.T, i, false};
                    }
                } else @compileError("Didn't find component name");
            },
            .@"struct" => {
                if (!std.meta.eql(@TypeOf(component), Const)) @compileError("Expected component to be a Const type");

                const res = resolveName(self, component.C);
                return .{res.@"0", res.@"1", res.@"2"};
            },
            .@"type" => return for (self.sparse_set_components, 0..) |comp_def, i| {
                if (comp_def.T != component) continue;

                return .{component, i, false};
            },
            else => @compileError("unsupported component query in tuple"),
        }
    }

    fn resolveNames(comptime self: WorldBuilder, comptime components: anytype) struct { [GetTupleLength(components)]type, [GetTupleLength(components)]usize, [GetTupleLength(components)]bool } {
        const length = GetTupleLength(components);
        var types: [length]type = undefined;
        var indices: [length]usize = undefined;
        var consts: [length]bool = undefined;

        for (components, 0..) |c, i| {
            const resolved = resolveName(self, c);
            types[i] = resolved.@"0";
            indices[i] = resolved.@"1";
            consts[i] = resolved.@"2";
        }

        return .{types, indices, consts};
    }

    pub fn Finalize(comptime b: WorldBuilder) type {
        return struct {
            const Self = @This();
            static_sparse_sets: StaticSparseSets(b.sparse_set_components),

            alloc: Allocator,

            free_entities: std.ArrayList(Entity),
            entity_max_id: u48,

            pub fn init(alloc: std.mem.Allocator) !Self {
                var self: Self = undefined;
                self.alloc = alloc;
                self.free_entities = .empty;
                self.entity_max_id = 0;

                inline for (0..b.sparse_set_components.len) |i| {
                    self.static_sparse_sets[i] = try .init(alloc);
                }

                return self;
            }

            pub fn deinit(self: *Self) void {
                self.free_entities.deinit(self.alloc);

                inline for (0..b.sparse_set_components.len) |i| {
                    self.getSparseSet(i).deinit(self.alloc);
                }
            }

            pub fn addEntity(self: *Self, comptime components: anytype) !TypedEntity(components) {
                const ent = try self.getNewEntity();

                const sparse_set_ixs = comptime b.resolveNames(components).@"1";
                inline for (sparse_set_ixs) |sparse_set_ix| {
                    const sparse_set = self.getSparseSet(sparse_set_ix);

                    try sparse_set.add(self.alloc, ent, false);
                }

                return TypedEntity(components).fromEntity(ent);
            }

            pub fn createEntity(self: *Self, comptime components: anytype, values: anytype) !TypedEntity(components) {
                const ent = try self.getNewEntity();

                const sparse_set_ixs = comptime b.resolveNames(components).@"1";
                inline for (sparse_set_ixs, values) |sparse_set_ix, value| {
                    const sparse_set = self.getSparseSet(sparse_set_ix);

                    const ptr = try sparse_set.add(self.alloc, ent, true);
                    ptr.* = value;
                }

                return TypedEntity(components).fromEntity(ent);
            }

            pub fn removeEntity(self: *Self, entity: Entity) !void {
                inline for (0..b.sparse_set_components.len) |i| {
                    self.getSparseSet(i).remove(entity);
                }

                try self.free_entities.append(self.alloc, .{
                    .generation = entity.generation + 1,
                    .id =  entity.id,
                });
            }

            /// caller needs to ensure that the typed `entity` is up to date, and no extra compoments are present for that entity
            pub fn removeEntityTyped(self: *Self, entity: anytype) !void {
                const indices = comptime b.resolveNames(@TypeOf(entity).tag).@"1";
                inline for (indices) |i| {
                    self.getSparseSet(i).remove(entity.erase());
                }

                try self.free_entities.append(self.alloc, .{
                    .generation = entity.generation + 1,
                    .id =  entity.id,
                });
            }

            pub fn extendEntity(self: *Self, entity: Entity, comptime components: anytype) !TryTupleToScalar(BuildReturnTuple(components)) {
                const indices = comptime b.resolveNames(components).@"1";
                var ret: BuildReturnTuple(components) = undefined;

                inline for (indices, 0..) |i, w_ix| {
                    ret[w_ix] = try self.getSparseSet(i).add(self.alloc, entity, true);
                }

                if (indices.len == 1) return ret[0] else return ret;
            }

            fn ExtendTypedEntity(comptime entity: type, comptime components: anytype) type {
                return TypedEntity(typeset.setUnion(entity.tag, components));
            }

            pub fn extendEntityTyped(self: *Self, entity: anytype, comptime components: anytype)
                !MergeTuples(ExtendTypedEntity(@TypeOf(entity), components), BuildReturnTuple(components)) {

                return mergeTuples(
                    ExtendTypedEntity(@TypeOf(entity), components).fromEntity(entity),
                    try self.extendEntity(entity.erase(), components),
                );
            }

            pub fn reduceEntity(self: *Self, entity: Entity, comptime components: anytype) void {
                const indices = comptime b.resolveNames(components).@"1";
                
                inline for (indices) |i| {
                    self.getSparseSet(i).remove(entity);
                }
            }

            fn ReduceTypedEntity(comptime entity: type, comptime components: anytype) type {
                return TypedEntity(typeset.setDifference(entity.tag, components));
            }

            pub fn reduceEntityTyped(self: *Self, entity: anytype, comptime components: anytype) ReduceTypedEntity(@TypeOf(entity), components) {
                const indices = comptime b.resolveNames(components).@"1";
                
                inline for (indices) |i| {
                    self.getSparseSet(i).remove(entity.erase());
                }

                return ReduceTypedEntity(@TypeOf(entity), components).fromEntity(entity);
            }

            pub fn getEntityComponents(self: *Self, entity: Entity, comptime components: anytype) !TryTupleToScalar(BuildReturnTuple(components)) {
                const indices = comptime b.resolveNames(components).@"1";
                var ret: BuildReturnTuple(components) = undefined;

                inline for (indices, 0..) |i, w_ix| {
                    ret[w_ix] = self.getSparseSet(i).has(entity, true) orelse return error.ComponentNotInEntity;
                }

                if (indices.len == 1) return ret[0] else return ret;
            }

            fn MakeQueryIterator(components: anytype) type {
                const types, const indices, const consts = b.resolveNames(components);
                var names: []const []const u8 = &.{};
                var anon_count: usize = 0;

                for (indices) |i| {
                    if (b.sparse_set_components[i].name) |name| {
                        names = names ++ &[_][]const u8{@tagName(name)};
                    } else {
                        names = names ++ &[_][]const u8{ std.fmt.comptimePrint("{}", .{anon_count}) };
                        anon_count += 1;
                    }
                }

                return QueryIterator(names, &types, &consts);
            }

            pub fn query(self: *Self, components: anytype) MakeQueryIterator(components) {
                const types, const indices, _ = comptime b.resolveNames(components);

                var sparse_sets: StaticSparseSetPtrs(types) = undefined;
                inline for (sparse_sets, 0..) |_, i| {
                    sparse_sets[i] = self.getSparseSet(indices[i]);
                }

                return MakeQueryIterator(components).init(sparse_sets);
            }

            fn getNewEntity(self: *Self) !Entity {
                if (self.free_entities.pop()) |e| {
                    return e;
                }

                inline for (0..b.sparse_set_components.len) |i| {
                    var sparse_set = self.getSparseSet(i);
                    try sparse_set.ensureSparseCount(self.alloc, sparse_set.sparse.items.len + 1);
                }

                self.entity_max_id += 1;
                return .{
                    .generation = 0,
                    .id = self.entity_max_id - 1,
                };
            }

            fn getSparseSet(self: *Self, comptime ix: usize) *SparseSet(b.sparse_set_components[ix].T) {
                return &self.static_sparse_sets[ix];
            }

            fn BuildReturnTuple(comptime components: anytype) type {
                if (isTuple(components)) |_| {
                    var types: []const type = &.{};

                    for (b.resolveNames(components).@"0") |c| {
                        types = types ++ &[_]type{*c};
                    }

                    return @Tuple(types);
                }
                @compileError("`components` needs to be a tuple");
            }
        };
    }
};

fn QueryIterator(comptime names: []const []const u8, comptime types: []const type, comptime consts: []const bool) type {
    const full_names = &[_][]const u8{ "entity" } ++ names;
    const full_types = comptime blk: {
        var tmp_types: []const type = &.{Entity};

        for (types, 0..) |t, i| {
            tmp_types = tmp_types ++ &[_]type{if (consts[i]) *const t else *t};
        }
        break :blk tmp_types;
    };
    const full_attrs = comptime blk: {
        var attrs: []const std.builtin.Type.StructField.Attributes = &.{};
        for (full_names) |_| {
            attrs = attrs ++ &[_]std.builtin.Type.StructField.Attributes{.{}};
        }

        break :blk attrs;
    };

    return struct {
        pub const Item = @Struct(.auto, null, full_names, full_types[0..full_names.len], full_attrs[0..full_names.len]);
        
        const Self = @This();

        sparse_sets: StaticSparseSetPtrs(types),
        smallest_dense: *std.ArrayList(Entity),
        next_ix: usize,

        pub fn init(sparse_sets: StaticSparseSetPtrs(types)) Self {
            var smallest_dense: *std.ArrayList(Entity) = &sparse_sets[0].dense_entities;
            var smallest_len: usize = std.math.maxInt(usize);
            inline for (sparse_sets) |sparse_set| {
                if (sparse_set.dense_entities.items.len < smallest_len) {
                    smallest_dense = &sparse_set.dense_entities;
                    smallest_len = sparse_set.dense_entities.items.len;
                }
            }

            return .{
                .sparse_sets = sparse_sets,
                .smallest_dense = smallest_dense,
                .next_ix = 1, // skip the first dense element since it's an invalid sentinel
            };
        }

        pub fn deinit(self: *Self) void {
            _ = self;
        }

        pub fn next(self: *Self) ?Item {
            while (self.next_ix < self.smallest_dense.items.len) {
                const entity = self.smallest_dense.items[self.next_ix];
                self.next_ix += 1;

                var ret: Item = undefined;
                ret.entity = entity;

                var all_present = true;
                inline for (names, 0..) |name, i| {
                    const ptr = self.sparse_sets[i].has(entity, true) orelse {
                        all_present = false;
                        break;
                    };
                    @field(ret, name) = ptr;
                }
                if (all_present) return ret;
            }
            return null;
        }
    };
}

fn StaticSparseSets(comptime sparse_set_components: []const Component) type {
    var field_types: []const type = &.{};

    for (sparse_set_components) |c| {
        field_types = field_types ++ &[_]type{SparseSet(c.T)};
    }

    return @Tuple(field_types);
}

fn StaticSparseSetPtrs(comptime types: anytype) type {
    var field_types: []const type = &.{};

    for (types) |t| {
        field_types = field_types ++ &[_]type{*SparseSet(t)};
    }

    return @Tuple(field_types);
}

fn SparseSet(comptime T: type) type {
    return struct {
        pub const C = T;

        sparse: std.ArrayList(u32),
        dense_entities: std.ArrayList(Entity),
        dense_components: std.ArrayList(C),

        const Self = @This();

        const empty: Self = .{
            .sparse = .empty,
            .dense_entities = .empty,
            .dense_components = .empty,
        };

        pub fn init(alloc: Allocator) !Self {
            var self = Self.empty;

            try self.dense_entities.append(alloc, .invalid);
            try self.dense_components.append(alloc, undefined);
            return self;
        }

        pub fn deinit(self: *Self, alloc: Allocator) void {
            self.dense_entities.deinit(alloc);
            self.dense_components.deinit(alloc);
            self.sparse.deinit(alloc);
        }

        pub fn ensureSparseCount(self: *Self, alloc: Allocator, count: usize) !void {
            try self.sparse.appendNTimes(alloc, 0, count - self.sparse.items.len);
        }

        pub fn add(self: *Self, alloc: Allocator, entity: Entity, comptime want_ptr: bool) !(if (want_ptr) *C else void) {
            const res = has(self, entity, want_ptr);
            if (want_ptr) {
                if (res) |ptr| return ptr;
            } else if (res) {
                return;
            }

            try self.dense_entities.append(alloc, entity);
            try self.dense_components.append(alloc, undefined);
            const ix = self.dense_entities.items.len - 1;
            self.sparse.items[entity.id] = @intCast(ix);

            if (want_ptr) {
                return &self.dense_components.items[ix];
            }
        }

        pub fn remove(self: *Self, entity: Entity) void {
            const dense_ix = self.sparse.items[entity.id];
            if (dense_ix == 0) return;

            if (self.dense_entities.items[dense_ix] != entity) return;
            const last = self.dense_entities.items[self.dense_entities.items.len - 1];

            _ = self.dense_entities.swapRemove(dense_ix);
            _ = self.dense_components.swapRemove(dense_ix);
            if (self.sparse.items.len > 1) { // if length == 1, then only the default invalid value is in dense
                self.sparse.items[last.id] = dense_ix;
            }
            self.sparse.items[entity.id] = 0;
        }

        pub inline fn has(self: *Self, e: Entity, comptime want_ptr: bool) (if (want_ptr) ?*C else bool) {
            if (want_ptr) {
                if (self.dense_entities.items[self.sparse.items[e.id]] == e) {
                    return &self.dense_components.items[self.sparse.items[e.id]];
                }

                return null;
            } else {
                return self.dense_entities.items[self.sparse.items[e.id]] == e;
            }
        }

        pub inline fn hasConst(self: *const Self, e: Entity, comptime want_ptr: bool) (if (want_ptr) ?*const C else bool) {
            if (want_ptr) {
                if (self.dense_entities.items[self.sparse.items[e.id]] == e) {
                    return &self.dense_components.items[self.sparse.items[e.id]];
                }

                return null;
            } else {
                return self.dense_entities.items[self.sparse.items[e.id]] == e;
            }
        }
    };
}

fn isTuple(comptime v: anytype) ?std.builtin.Type.Struct {
    const info = @typeInfo(@TypeOf(v));

    if (info != .@"struct" or !info.@"struct".is_tuple) return null;
    return info.@"struct";
}

fn TryTupleToScalar(comptime T: type) type {
    const info = @typeInfo(T);

    if (info == .@"struct" and info.@"struct".is_tuple) {
        if (info.@"struct".fields.len == 1)
            return info.@"struct".fields[0].type;
    }

    return T;
}

fn GetTupleLength(comptime v: anytype) usize {
    if (isTuple(v)) |info| return info.fields.len;

    @compileError("Not a tuple");
}

fn MergeTuples(A: type, B: type) type {
    var types: []const type = &.{};

    switch (@typeInfo(A)) {
        .@"struct" => |info| {
            if (!info.is_tuple) {
                types = types ++ &[_]type{A};
            } else for (info.fields) |f| {
                types = types ++ &[_]type{f.type};
            }
        },
        else => types = types ++ &[_]type{A},
    }

    switch (@typeInfo(B)) {
        .@"struct" => |info| {
            if (!info.is_tuple) {
                types = types ++ &[_]type{B};
            } else for (info.fields) |f| {
                types = types ++ &[_]type{f.type};
            }
        },
        else => types = types ++ &[_]type{B},
    }

    return @Tuple(types);
}

fn mergeTuples(a: anytype, b: anytype) MergeTuples(@TypeOf(a), @TypeOf(b)) {
    var ret: MergeTuples(@TypeOf(a), @TypeOf(b)) = undefined;

    const a_len = comptime switch (@typeInfo(@TypeOf(a))) {
        .@"struct" => |info| if (info.is_tuple) info.fields.len else 1,
        else => 1,
    };
    const b_len = comptime switch (@typeInfo(@TypeOf(b))) {
        .@"struct" => |info| if (info.is_tuple) info.fields.len else 1,
        else => 1,
    };

    if (a_len != 1) {
        inline for (a, 0..) |x, i| {
            ret[i] = x;
        }
    } else ret[0] = a;

    if (b_len != 1) {
        inline for (b, a_len..) |x, i| {
            ret[i] = x;
        }
    } else ret[a_len] = b;

    return ret;
}

// --- Entity tests ---

test "entity - fields and comparison" {
    const e1 = Entity{ .generation = 0, .id = 42 };
    try std.testing.expectEqual(@as(u16, 0), e1.generation);
    try std.testing.expectEqual(@as(u48, 42), e1.id);

    const e2 = Entity{ .generation = 1, .id = 42 };
    try std.testing.expect(e1 != e2);

    const e3 = Entity{ .generation = 0, .id = 99 };
    try std.testing.expect(e1 != e3);
}

test "entity - invalid sentinel" {
    try std.testing.expectEqual(std.math.maxInt(u16), Entity.invalid.generation);
    try std.testing.expectEqual(std.math.maxInt(u48), Entity.invalid.id);
}

// --- TypedEntity tests ---

test "typed entity - erase" {
    const TE = TypedEntity(u32);
    const te = TE{ .generation = 5, .id = 100 };
    const entity = te.erase();
    try std.testing.expectEqual(@as(u16, 5), entity.generation);
    try std.testing.expectEqual(@as(u48, 100), entity.id);
}

test "typed entity - tag" {
    try std.testing.expectEqual(TypedEntity(u32).tag, u32);
    try std.testing.expectEqual(TypedEntity(bool).tag, bool);
}

// --- SparseSet tests ---

test "sparse set - init has empty" {
    var set = try SparseSet(u32).init(std.testing.allocator);
    defer set.deinit(std.testing.allocator);

    try set.ensureSparseCount(std.testing.allocator, 1);
    try std.testing.expect(!set.has(Entity{ .generation = 0, .id = 0 }, false));
}

test "sparse set - add and has" {
    var set = try SparseSet(u32).init(std.testing.allocator);
    defer set.deinit(std.testing.allocator);

    try set.ensureSparseCount(std.testing.allocator, 1);
    const e = Entity{ .generation = 0, .id = 0 };

    try set.add(std.testing.allocator, e, false);
    try std.testing.expect(set.has(e, false));
}

test "sparse set - add with pointer" {
    var set = try SparseSet(u32).init(std.testing.allocator);
    defer set.deinit(std.testing.allocator);

    try set.ensureSparseCount(std.testing.allocator, 1);
    const e = Entity{ .generation = 0, .id = 0 };

    const ptr = try set.add(std.testing.allocator, e, true);
    ptr.* = 42;

    const result = set.has(e, true);
    try std.testing.expect(result != null);
    if (result) |p| try std.testing.expectEqual(@as(u32, 42), p.*);
}

test "sparse set - idempotent add" {
    var set = try SparseSet(u32).init(std.testing.allocator);
    defer set.deinit(std.testing.allocator);

    try set.ensureSparseCount(std.testing.allocator, 1);
    const e = Entity{ .generation = 0, .id = 0 };

    try set.add(std.testing.allocator, e, false);
    try set.add(std.testing.allocator, e, false);
    try std.testing.expectEqual(@as(usize, 2), set.dense_entities.items.len);
}

test "sparse set - idempotent add with pointer" {
    var set = try SparseSet(u32).init(std.testing.allocator);
    defer set.deinit(std.testing.allocator);

    try set.ensureSparseCount(std.testing.allocator, 1);
    const e = Entity{ .generation = 0, .id = 0 };

    const ptr1 = try set.add(std.testing.allocator, e, true);
    ptr1.* = 42;
    const ptr2 = try set.add(std.testing.allocator, e, true);
    try std.testing.expectEqual(@as(u32, 42), ptr2.*);
    try std.testing.expect(ptr1 == ptr2);
}

test "sparse set - remove" {
    var set = try SparseSet(u32).init(std.testing.allocator);
    defer set.deinit(std.testing.allocator);

    try set.ensureSparseCount(std.testing.allocator, 1);
    const e = Entity{ .generation = 0, .id = 0 };

    try set.add(std.testing.allocator, e, false);
    try std.testing.expect(set.has(e, false));

    set.remove(e);
    try std.testing.expect(!set.has(e, false));
}

test "sparse set - remove non-existent" {
    var set = try SparseSet(u32).init(std.testing.allocator);
    defer set.deinit(std.testing.allocator);

    try set.ensureSparseCount(std.testing.allocator, 1);
    set.remove(Entity{ .generation = 0, .id = 0 });
}

test "sparse set - re-add after remove with bumped generation" {
    var set = try SparseSet(u32).init(std.testing.allocator);
    defer set.deinit(std.testing.allocator);

    try set.ensureSparseCount(std.testing.allocator, 1);
    const e0 = Entity{ .generation = 0, .id = 0 };
    const e1 = Entity{ .generation = 1, .id = 0 };

    try set.add(std.testing.allocator, e0, false);
    try std.testing.expect(set.has(e0, false));
    try std.testing.expect(!set.has(e1, false));

    set.remove(e0);
    try std.testing.expect(!set.has(e0, false));

    try set.add(std.testing.allocator, e1, false);
    try std.testing.expect(set.has(e1, false));
    try std.testing.expect(!set.has(e0, false));
}

test "sparse set - compaction" {
    var set = try SparseSet(u32).init(std.testing.allocator);
    defer set.deinit(std.testing.allocator);

    try set.ensureSparseCount(std.testing.allocator, 3);
    const a = Entity{ .generation = 0, .id = 0 };
    const b = Entity{ .generation = 0, .id = 1 };
    const c = Entity{ .generation = 0, .id = 2 };

    try set.add(std.testing.allocator, a, false);
    try set.add(std.testing.allocator, b, false);
    try set.add(std.testing.allocator, c, false);

    set.remove(b);
    try std.testing.expect(!set.has(b, false));
    try std.testing.expect(set.has(a, false));
    try std.testing.expect(set.has(c, false));

    set.remove(a);
    try std.testing.expect(!set.has(a, false));
    try std.testing.expect(set.has(c, false));

    set.remove(c);
    try std.testing.expect(!set.has(c, false));
    try std.testing.expectEqual(@as(usize, 1), set.dense_entities.items.len);
}

// --- World tests ---

fn TestWorldType(comptime component_types: anytype) type {
    var wb = WorldBuilder.init();
    inline for (component_types) |T| {
        wb.addComponent(T);
    }
    return wb.Finalize();
}

test "world - init deinit" {
    const World = TestWorldType(.{u32});
    var world = try World.init(std.testing.allocator);
    defer world.deinit();
}

test "world - init deinit no components" {
    const World = TestWorldType(.{});
    var world = try World.init(std.testing.allocator);
    defer world.deinit();
}

test "world - add entity" {
    const World = TestWorldType(.{u32});
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e = try world.addEntity(.{u32});
    try std.testing.expectEqual(@as(u16, 0), e.generation);
    try std.testing.expectEqual(@as(u48, 0), e.id);
    try std.testing.expectEqual(@as(u48, 1), world.entity_max_id);
}

test "world - add entity no components" {
    const World = TestWorldType(.{u32});
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e = try world.addEntity(.{});
    try std.testing.expectEqual(@as(u16, 0), e.generation);
    try std.testing.expectEqual(@as(u48, 0), e.id);
}

test "world - add entity with multiple components" {
    const World = TestWorldType(.{ u32, u64, bool });
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e = try world.addEntity(.{ u32, u64, bool });
    try std.testing.expectEqual(@as(u16, 0), e.generation);

    inline for (0..3) |i| {
        try std.testing.expect(world.static_sparse_sets[i].has(e.erase(), false));
    }
}

test "world - add entity returns unique ids" {
    const World = TestWorldType(.{u32});
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e1 = try world.addEntity(.{u32});
    const e2 = try world.addEntity(.{u32});
    try std.testing.expect(e1.id != e2.id);
    try std.testing.expect(e1 != e2);
}

test "world - remove entity" {
    const World = TestWorldType(.{u32});
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e = try world.addEntity(.{u32});
    try world.removeEntity(e.erase());

    try std.testing.expectEqual(@as(usize, 1), world.free_entities.items.len);
    const freed = world.free_entities.items[0];
    try std.testing.expectEqual(e.id, freed.id);
    try std.testing.expectEqual(@as(u16, 1), freed.generation);
}

test "world - remove entity clears sparse sets" {
    const World = TestWorldType(.{ u32, u64 });
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e = try world.addEntity(.{ u32, u64 });
    try world.removeEntity(e.erase());

    inline for (0..2) |i| {
        try std.testing.expect(!world.static_sparse_sets[i].has(e.erase(), false));
    }
}

test "world - entity recycling" {
    const World = TestWorldType(.{u32});
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e1 = try world.addEntity(.{u32});
    try world.removeEntity(e1.erase());

    const e2 = try world.addEntity(.{u32});
    try std.testing.expectEqual(e1.id, e2.id);
    try std.testing.expectEqual(@as(u16, 1), e2.generation);
}

test "world - extend entity" {
    const World = TestWorldType(.{ u32, u64 });
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e = try world.addEntity(.{u32});
    const ptr = try world.extendEntity(e.erase(), .{u64});
    ptr.* = 100;

    try std.testing.expect(world.static_sparse_sets.@"0".has(e.erase(), false));
    try std.testing.expect(world.static_sparse_sets.@"1".has(e.erase(), false));

    const check = world.static_sparse_sets.@"1".has(e.erase(), true);
    try std.testing.expect(check != null);
    if (check) |p| try std.testing.expectEqual(@as(u64, 100), p.*);
}

test "world - extend entity is idempotent" {
    const World = TestWorldType(.{ u32, u64 });
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e = try world.addEntity(.{u32});

    const e_, const ptr1 = try world.extendEntityTyped(e, .{u64});
    ptr1.* = 42;

    _, const ptr2 = try world.extendEntityTyped(e_, .{u64});

    try std.testing.expectEqual(@as(u64, 42), ptr2.*);
    try std.testing.expect(ptr1 == ptr2);
}

test "world - remove after extend" {
    const World = TestWorldType(.{ u32, u64 });
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e = try world.addEntity(.{u32});
    _ = try world.extendEntity(e.erase(), .{u64});
    try world.removeEntity(e.erase());

    inline for (0..2) |i| {
        try std.testing.expect(!world.static_sparse_sets[i].has(e.erase(), false));
    }
    try std.testing.expectEqual(@as(usize, 1), world.free_entities.items.len);
}

test "world - multiple entities with varied components" {
    const World = TestWorldType(.{ u32, u64, bool });
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const a = try world.addEntity(.{u32});
    const b = try world.addEntity(.{ u32, u64 });
    const c = try world.addEntity(.{ u32, u64, bool });

    try std.testing.expect(world.static_sparse_sets.@"0".has(a.erase(), false));
    try std.testing.expect(!world.static_sparse_sets.@"1".has(a.erase(), false));
    try std.testing.expect(!world.static_sparse_sets.@"2".has(a.erase(), false));

    try std.testing.expect(world.static_sparse_sets.@"0".has(b.erase(), false));
    try std.testing.expect(world.static_sparse_sets.@"1".has(b.erase(), false));
    try std.testing.expect(!world.static_sparse_sets.@"2".has(b.erase(), false));

    try std.testing.expect(world.static_sparse_sets.@"0".has(c.erase(), false));
    try std.testing.expect(world.static_sparse_sets.@"1".has(c.erase(), false));
    try std.testing.expect(world.static_sparse_sets.@"2".has(c.erase(), false));
}

test "createEntity" {
    const World = TestWorldType(.{ u32, u64, ?u32 });
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e = try world.createEntity(.{ u32, ?u32 }, .{ 100, null });

    try std.testing.expect(world.static_sparse_sets.@"0".has(e.erase(), false));
    try std.testing.expect(world.static_sparse_sets.@"2".has(e.erase(), false));
}

test "world - remove entity typed" {
    const World = TestWorldType(.{ u32 });
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e = try world.addEntity(.{u32});
    try world.removeEntityTyped(e);

    try std.testing.expectEqual(@as(usize, 1), world.free_entities.items.len);
    const freed = world.free_entities.items[0];
    try std.testing.expectEqual(e.id, freed.id);
    try std.testing.expectEqual(@as(u16, 1), freed.generation);
    try std.testing.expect(!world.static_sparse_sets.@"0".has(e.erase(), false));
}

test "world - remove entity typed clears owned sets only" {
    const World = TestWorldType(.{ u32, u64 });
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e = try world.addEntity(.{u32});
    try world.removeEntityTyped(e);

    // only removed from sparse set 0 (u32), not 1 (u64) — entity never had u64
    try std.testing.expect(!world.static_sparse_sets.@"0".has(e.erase(), false));
    // free list is still populated
    try std.testing.expectEqual(@as(usize, 1), world.free_entities.items.len);
}

test "world - reduce entity" {
    const World = TestWorldType(.{ u32, u64 });
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e = try world.addEntity(.{ u32, u64 });
    world.reduceEntity(e.erase(), .{u64});

    try std.testing.expect(world.static_sparse_sets.@"0".has(e.erase(), false));
    try std.testing.expect(!world.static_sparse_sets.@"1".has(e.erase(), false));
}

test "world - reduce entity typed" {
    const World = TestWorldType(.{ u32, u64 });
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e = try world.addEntity(.{ u32, u64 });
    const reduced = world.reduceEntityTyped(e, .{u64});

    try std.testing.expectEqual(e.id, reduced.id);
    try std.testing.expectEqual(e.generation, reduced.generation);
    try std.testing.expect(world.static_sparse_sets.@"0".has(e.erase(), false));
    try std.testing.expect(!world.static_sparse_sets.@"1".has(e.erase(), false));
}

test "world - get entity components" {
    const World = TestWorldType(.{ u32, u64 });
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e = try world.createEntity(.{ u32, u64 }, .{ 10, 20 });

    const c32 = try world.getEntityComponents(e.erase(), .{u32});
    try std.testing.expectEqual(@as(u32, 10), c32.*);

    const c64 = try world.getEntityComponents(e.erase(), .{u64});
    try std.testing.expectEqual(@as(u64, 20), c64.*);

    const both = try world.getEntityComponents(e.erase(), .{ u32, u64 });
    try std.testing.expectEqual(@as(u32, 10), both.@"0".*);
    try std.testing.expectEqual(@as(u64, 20), both.@"1".*);
}

test "world - get entity components missing returns error" {
    const World = TestWorldType(.{ u32, u64 });
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e = try world.addEntity(.{u32});
    try std.testing.expectError(error.ComponentNotInEntity, world.getEntityComponents(e.erase(), .{u64}));
}

test "naming" {
    const World = comptime blk: {
        var wb = WorldBuilder.init();
        wb.addComponentNamed(.dt, f32);
        wb.addComponentNamed(.pos, [3]f32);

        break :blk wb.Finalize();
    };

    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e = try world.createEntity(.{.dt, .pos}, .{0.0016, .{0.5, 0.1, 1.2}});

    const dt, const pos = try world.getEntityComponents(e.erase(), .{.dt, .pos});

    try std.testing.expectEqual(0.0016, dt.*);
    try std.testing.expectEqual([3]f32{0.5, 0.1, 1.2}, pos.*);

    try std.testing.expect(world.static_sparse_sets.@"0".has(e.erase(), false));
    try std.testing.expect(world.static_sparse_sets.@"1".has(e.erase(), false));
}

test "naming - addEntity" {
    const World = comptime blk: {
        var wb = WorldBuilder.init();
        wb.addComponentNamed(.dt, f32);
        wb.addComponentNamed(.pos, [3]f32);
        break :blk wb.Finalize();
    };

    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e = try world.addEntity(.{.dt, .pos});
    try std.testing.expectEqual(@as(u16, 0), e.generation);

    try std.testing.expect(world.static_sparse_sets.@"0".has(e.erase(), false));
    try std.testing.expect(world.static_sparse_sets.@"1".has(e.erase(), false));
}

test "naming - removeEntityTyped" {
    const World = comptime blk: {
        var wb = WorldBuilder.init();
        wb.addComponentNamed(.dt, f32);
        break :blk wb.Finalize();
    };

    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e = try world.addEntity(.{.dt});
    try world.removeEntityTyped(e);

    try std.testing.expectEqual(@as(usize, 1), world.free_entities.items.len);
    try std.testing.expect(!world.static_sparse_sets.@"0".has(e.erase(), false));
}

test "naming - extendEntityTyped" {
    const World = comptime blk: {
        var wb = WorldBuilder.init();
        wb.addComponentNamed(.dt, f32);
        wb.addComponentNamed(.vel, f64);
        break :blk wb.Finalize();
    };

    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e = try world.addEntity(.{.dt});
    const e2, const ptr = try world.extendEntityTyped(e, .{.vel});
    ptr.* = 3.14;

    try std.testing.expect(world.static_sparse_sets.@"0".has(e.erase(), false));
    try std.testing.expect(world.static_sparse_sets.@"1".has(e.erase(), false));

    const check = world.static_sparse_sets.@"1".has(e.erase(), true);
    try std.testing.expect(check != null);
    if (check) |p| try std.testing.expectEqual(@as(f64, 3.14), p.*);

    try std.testing.expectEqual(e.generation, e2.generation);
    try std.testing.expectEqual(e.id, e2.id);
}

test "naming - reduceEntityTyped" {
    const World = comptime blk: {
        var wb = WorldBuilder.init();
        wb.addComponentNamed(.dt, f32);
        wb.addComponentNamed(.vel, f64);
        break :blk wb.Finalize();
    };

    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const e = try world.addEntity(.{.dt, .vel});
    const reduced = world.reduceEntityTyped(e, .{.vel});

    try std.testing.expectEqual(e.id, reduced.id);
    try std.testing.expect(world.static_sparse_sets.@"0".has(e.erase(), false));
    try std.testing.expect(!world.static_sparse_sets.@"1".has(e.erase(), false));
}

// --- Query tests ---

test "query - empty world" {
    const World = TestWorldType(.{u32});
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    var q = world.query(.{u32});
    try std.testing.expect(q.next() == null);
}

test "query - basic" {
    const World = TestWorldType(.{ u32, u64, bool });
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    const a = try world.createEntity(.{ u32, u64 }, .{ 10, 100 });
    const b = try world.createEntity(.{ u32, u64, bool }, .{ 20, 200, true });
    _ = try world.createEntity(.{bool}, .{false});

    var q = world.query(.{ u32, u64 });
    var count: usize = 0;
    while (q.next()) |item| {
        if (item.entity == a.erase()) {
            try std.testing.expectEqual(@as(u32, 10), item.@"0".*);
            try std.testing.expectEqual(@as(u64, 100), item.@"1".*);
        } else if (item.entity == b.erase()) {
            try std.testing.expectEqual(@as(u32, 20), item.@"0".*);
            try std.testing.expectEqual(@as(u64, 200), item.@"1".*);
        } else {
            return error.TestUnexpectedResult;
        }
        count += 1;
    }
    try std.testing.expectEqual(@as(usize, 2), count);
}

test "query - const modifier" {
    const World = TestWorldType(.{ u32, u64 });
    var world = try World.init(std.testing.allocator);
    defer world.deinit();

    _ = try world.createEntity(.{ u32, u64 }, .{ 5, 50 });

    var q = world.query(.{ Const{.C = u32}, u64 });
    const item = q.next() orelse return error.TestUnexpectedResult;
    try std.testing.expect(q.next() == null);
    try std.testing.expectEqual(@as(u48, 0), item.entity.id);

    // const component yields a *const pointer; the unmodified one stays mutable
    const c32: *const u32 = item.@"0";
    try std.testing.expectEqual(@as(u32, 5), c32.*);
    const c64: *u64 = item.@"1";
    try std.testing.expectEqual(@as(u64, 50), c64.*);
}
