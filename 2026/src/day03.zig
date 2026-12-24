const std = @import("std");

const Result = @import("main.zig").Result;

pub fn solution(input: []u8, alloc: std.mem.Allocator) !Result {
    const line_length = std.mem.findScalar(u8, input, '\n') orelse return error.InvalidInput;
    const num_lines = input.len / (line_length + 1);
    const num_spaces = line_length * num_lines;

    var forest = try std.bit_set.DynamicManaged.initEmpty(alloc, num_spaces);
    defer forest.deinit();

    var newlines_skipped: usize = 0;
    for (input, 0..) |cell, i| {
        switch (cell) {
            '#' => forest.set(i - newlines_skipped),
            '.' => {
                // initEmpty defaults to unset
            },
            '\n' => newlines_skipped += 1,
            else => return error.InvalidInput,
        }
    }

    var num_squares_aligned: u32 = 0;
    var num_squares_unaligned: u32 = 0;

    var iter = forest.iterator(.{});
    while (iter.next()) |tree_index1| {
        const x1 = tree_index1 % line_length;
        const y1 = tree_index1 / line_length;

        var iter2 = iter;
        while (iter2.next()) |tree_index2| {
            const x2 = tree_index2 % line_length;
            const y2 = tree_index2 / line_length;
            if (x2 <= x1) {
                continue;
            }

            const dx = x2 - x1;
            const dy = y2 - y1;

            const x3 = std.math.sub(usize, x1, dy) catch continue;
            const y3 = y1 + dx;

            const x4 = std.math.sub(usize, x2, dy) catch continue;
            const y4 = y2 + dx;

            const index3 = x3 + line_length * y3;
            const index4 = x4 + line_length * y4;

            if (index3 >= num_spaces) {
                continue;
            }
            if (index4 >= num_spaces) {
                continue;
            }

            if (forest.isSet(index3) and
                forest.isSet(index4))
            {
                num_squares_unaligned += 1;
                if (dy == 0) {
                    num_squares_aligned += 1;
                }
            }
        }
    }

    return .{ .first = num_squares_aligned, .second = num_squares_unaligned };
}
