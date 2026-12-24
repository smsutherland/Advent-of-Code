const std = @import("std");

const Result = @import("main.zig").Result;

pub fn solution(input: []const u8, alloc: std.mem.Allocator) !Result {
    var id_counts = std.hash_map.AutoHashMap(u32, u32).init(alloc);
    defer id_counts.deinit();

    var lines = std.mem.splitScalar(u8, input, '\n');
    while (lines.next()) |line| {
        if (line.len == 0) {
            continue;
        }
        const id = try std.fmt.parseInt(u32, line, 10);
        const entry = try id_counts.getOrPutValue(id, 0);
        entry.value_ptr.* += 1;
    }

    var max_ids = [_]u32{ 0, 0, 0 };
    var max_counts = [_]u32{ 0, 0, 0 };
    var iter = id_counts.iterator();
    while (iter.next()) |entry| {
        const count = entry.value_ptr.*;
        for (0..3) |i| {
            if (count > max_counts[i]) {
                for (0..2 - i) |j| {
                    max_ids[2 - j] = max_ids[1 - j];
                    max_counts[2 - j] = max_counts[1 - j];
                }
                max_ids[i] = entry.key_ptr.*;
                max_counts[i] = count;
                break;
            }
        }
    }

    var min_ids = [_]u32{ 0, 0, 0 };
    var min_counts = [_]u32{ std.math.maxInt(u32), std.math.maxInt(u32), std.math.maxInt(u32) };
    iter = id_counts.iterator();
    while (iter.next()) |entry| {
        const count = entry.value_ptr.*;
        for (0..3) |i| {
            if (count < min_counts[i]) {
                for (0..2 - i) |j| {
                    min_ids[2 - j] = min_ids[1 - j];
                    min_counts[2 - j] = min_counts[1 - j];
                }
                min_ids[i] = entry.key_ptr.*;
                min_counts[i] = count;
                break;
            }
        }
    }

    const first = max_ids[0] * max_ids[1] * max_ids[2];
    const second = min_ids[0] * min_ids[1] * min_ids[2];

    return .{ .first = first, .second = second };
}
