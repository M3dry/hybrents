const std = @import("std");

/// Tuple type where all N fields have the given scalar type.
pub fn SplatTuple(comptime Scalar: type, comptime n: usize) type {
    var types: [n]type = undefined;
    for (0..n) |i| {
        types[i] = Scalar;
    }
    return @Tuple(&types);
}

/// Type-set tuple TYPE for a given slice of types.
pub fn TypeSet(comptime types: []const type) type {
    return SplatTuple(type, types.len);
}

/// Build a type-set tuple VALUE from a slice of types.
pub fn make(comptime types: []const type) TypeSet(types) {
    var ret: TypeSet(types) = undefined;
    for (types, 0..) |t, i| {
        ret[i] = t;
    }
    return ret;
}

/// Check if a set contains an item (type or enum literal or any comparable value).
pub fn contains(comptime set: anytype, comptime item: anytype) bool {
    inline for (set) |e| {
        if (@TypeOf(e) == @TypeOf(item) and e == item) return true;
    }
    return false;
}

fn dedupFieldTypes(comptime a: anytype) []const type {
    var types: []const type = &.{};
    inline for (a, 0..) |e, i| {
        var dup = false;
        inline for (0..i) |j| {
            if (@TypeOf(a[j]) == @TypeOf(e) and a[j] == e) {
                dup = true;
                break;
            }
        }
        if (!dup) types = types ++ &[_]type{@TypeOf(e)};
    }
    return types;
}

fn UnionType(comptime a: anytype, comptime b: anytype) type {
    var field_types: []const type = &.{};
    field_types = field_types ++ dedupFieldTypes(a);
    inline for (b) |e| {
        if (!contains(a, e)) field_types = field_types ++ &[_]type{@TypeOf(e)};
    }
    return @Tuple(field_types);
}

fn DifferenceType(comptime a: anytype, comptime b: anytype) type {
    var field_types: []const type = &.{};
    inline for (a) |e| {
        if (!contains(b, e)) field_types = field_types ++ &[_]type{@TypeOf(e)};
    }
    return @Tuple(field_types);
}

fn IntersectionType(comptime a: anytype, comptime b: anytype) type {
    var field_types: []const type = &.{};
    inline for (a) |e| {
        if (contains(b, e)) field_types = field_types ++ &[_]type{@TypeOf(e)};
    }
    return @Tuple(field_types);
}

/// Union of two sets (deduplicated). Works with types, enum literals, or mixed tuples.
pub fn setUnion(comptime a: anytype, comptime b: anytype) UnionType(a, b) {
    if (comptime @typeInfo(UnionType(a, b)).@"struct".fields.len == 0) return .{};
    var result: UnionType(a, b) = undefined;
    var i: usize = 0;
    inline for (a, 0..) |e, j| {
        var dup = false;
        inline for (0..j) |k| {
            if (@TypeOf(a[k]) == @TypeOf(e) and a[k] == e) {
                dup = true;
                break;
            }
        }
        if (!dup) {
            result[i] = e;
            i += 1;
        }
    }
    inline for (b) |e| {
        if (!contains(a, e)) {
            result[i] = e;
            i += 1;
        }
    }
    return result;
}

/// Difference: items in `a` but not in `b`.
pub fn setDifference(comptime a: anytype, comptime b: anytype) DifferenceType(a, b) {
    if (comptime @typeInfo(DifferenceType(a, b)).@"struct".fields.len == 0) return .{};
    var result: DifferenceType(a, b) = undefined;
    var i: usize = 0;
    inline for (a) |e| {
        if (!contains(b, e)) {
            result[i] = e;
            i += 1;
        }
    }
    return result;
}

/// Intersection: items present in both sets.
pub fn setIntersection(comptime a: anytype, comptime b: anytype) IntersectionType(a, b) {
    if (comptime @typeInfo(IntersectionType(a, b)).@"struct".fields.len == 0) return .{};
    var result: IntersectionType(a, b) = undefined;
    var i: usize = 0;
    inline for (a) |e| {
        if (contains(b, e)) {
            result[i] = e;
            i += 1;
        }
    }
    return result;
}

// --- Tests ---

fn count(comptime set: anytype) usize {
    var n: usize = 0;
    inline for (set) |_| n += 1;
    return n;
}

test "make + contains" {
    const s = make(&.{u32, u64});
    try std.testing.expect(contains(s, u32));
    try std.testing.expect(contains(s, u64));
    try std.testing.expect(!contains(s, bool));
    try std.testing.expectEqual(@as(usize, 2), count(s));
}

test "make from empty" {
    const s = make(&.{});
    try std.testing.expectEqual(@as(usize, 0), count(s));
}

test "contains from literal" {
    try std.testing.expect(contains(.{u32, u64}, u32));
    try std.testing.expect(!contains(.{u32, u64}, bool));
}

test "setUnion" {
    const s = setUnion(.{u32, u64}, .{u64, bool});
    try std.testing.expect(contains(s, u32));
    try std.testing.expect(contains(s, u64));
    try std.testing.expect(contains(s, bool));
    try std.testing.expectEqual(@as(usize, 3), count(s));
}

test "setUnion dedup" {
    const s = setUnion(.{u32, u32}, .{u32});
    try std.testing.expectEqual(@as(usize, 1), count(s));
    try std.testing.expectEqual(@as(usize, 1), count(setUnion(s, .{u32})));
}

test "setUnion with empty" {
    const s = setUnion(.{u32}, &.{});
    try std.testing.expectEqual(@as(usize, 1), count(s));
    try std.testing.expect(contains(s, u32));

    const s2 = setUnion(.{}, .{u32});
    try std.testing.expectEqual(@as(usize, 1), count(s2));
}

test "setUnion with enum literals" {
    const s = setUnion(.{.dt, .pos}, .{.vel, .pos});
    try std.testing.expect(contains(s, .dt));
    try std.testing.expect(contains(s, .pos));
    try std.testing.expect(contains(s, .vel));
    try std.testing.expectEqual(@as(usize, 3), count(s));
}

test "setUnion mixed" {
    const s = setUnion(.{.dt, u32}, .{u64, .dt});
    try std.testing.expect(contains(s, .dt));
    try std.testing.expect(contains(s, u32));
    try std.testing.expect(contains(s, u64));
    try std.testing.expectEqual(@as(usize, 3), count(s));
}

test "setDifference" {
    const s = setDifference(.{u32, u64, bool}, .{u64});
    try std.testing.expect(contains(s, u32));
    try std.testing.expect(!contains(s, u64));
    try std.testing.expect(contains(s, bool));
    try std.testing.expectEqual(@as(usize, 2), count(s));
}

test "setDifference no overlap" {
    const s = setDifference(.{u32, u64}, .{bool});
    try std.testing.expectEqual(@as(usize, 2), count(s));
}

test "setDifference empty result" {
    const s = setDifference(.{u32}, .{u32});
    try std.testing.expectEqual(@as(usize, 0), count(s));
}

test "setDifference with enum literals" {
    const s = setDifference(.{.dt, .pos, .vel}, .{.pos});
    try std.testing.expect(contains(s, .dt));
    try std.testing.expect(!contains(s, .pos));
    try std.testing.expect(contains(s, .vel));
    try std.testing.expectEqual(@as(usize, 2), count(s));
}

test "setIntersection" {
    const s = setIntersection(.{u32, u64, bool}, .{u64, f64});
    try std.testing.expect(!contains(s, u32));
    try std.testing.expect(contains(s, u64));
    try std.testing.expect(!contains(s, bool));
    try std.testing.expect(!contains(s, f64));
    try std.testing.expectEqual(@as(usize, 1), count(s));
}

test "setIntersection no overlap" {
    const s = setIntersection(.{u32}, .{u64});
    try std.testing.expectEqual(@as(usize, 0), count(s));
}

test "setIntersection with enum literals" {
    const s = setIntersection(.{.dt, .pos, .vel}, .{.pos, .mass});
    try std.testing.expect(!contains(s, .dt));
    try std.testing.expect(contains(s, .pos));
    try std.testing.expect(!contains(s, .vel));
    try std.testing.expect(!contains(s, .mass));
    try std.testing.expectEqual(@as(usize, 1), count(s));
}
