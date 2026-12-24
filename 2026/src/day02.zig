const std = @import("std");

const Result = @import("main.zig").Result;

pub fn solution(input: []u8, alloc: std.mem.Allocator) !Result {
    _ = alloc;

    const valid_input = blk: {
        for (0..input.len) |i| {
            input[i] = switch (input[i]) {
                'r' => 0,
                'o' => 1,
                'y' => 2,
                'g' => 3,
                'b' => 4,
                'v' => 5,
                '\n' => break :blk input[0..i],
                else => return error.InvalidInput,
            };
        }
        break :blk input;
    };

    var has_instruction = [6]bool{ false, false, false, false, false, false };
    var index: u8 = 0;
    var distance: u32 = 0;
    for (valid_input) |next| {
        has_instruction[next] = true;

        if (next > index) {
            distance += next - index;
        } else {
            distance += (6 - index) + next;
        }

        index = next;
    }

    var max_dist = 6 * valid_input.len - 5;
    for (has_instruction[1..]) |has| {
        if (!has) {
            max_dist += 1;
        } else {
            break;
        }
    }

    return .{ .first = distance, .second = max_dist };
}
