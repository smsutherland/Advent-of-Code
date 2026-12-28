const std = @import("std");

const Result = @import("main.zig").Result;

pub fn solution(input: []u8, alloc: std.mem.Allocator) !Result {
    _ = alloc;
    for (0..input.len) |i| {
        input[i] = switch (input[i]) {
            'r' => 1 << 0,
            'o' => 1 << 1,
            'y' => 1 << 2,
            'g' => 1 << 3,
            'b' => 1 << 4,
            'v' => 1 << 5,
            '?' => 0,
            '\n' => 1 << 7,
            else => return error.InvalidInput,
        };
    }

    var lines = std.mem.splitScalar(u8, input, 1 << 7);

    var first: u64 = 0;

    while (lines.next()) |line| {
        if (line.len == 0) {
            break;
        }

        first += run(8, true, line);
    }

    return .{ .first = first, .second = run(2000, true, input) };
}

inline fn run(buflen: comptime_int, comptime use_vector: bool, input: []const u8) usize {
    var buf: [buflen]u8 = undefined;
    for (1..buflen + 1) |i| {
        buf = std.mem.zeroes(@TypeOf(buf));

        var newlines: usize = 0;
        for (0..input.len) |j| {
            if (input[j] != 1 << 7) {
                const buf_index = (j - newlines) % i;
                buf[buf_index] |= input[j];
            } else {
                newlines += 1;
            }
        }

        if (use_vector) {
            const vec: @Vector(buflen, u8) = buf;

            const pop = @popCount(vec);
            const ones: @Vector(buflen, u8) = @splat(1);
            const okay: @Vector(buflen, bool) = pop <= ones;
            if (@reduce(.And, okay)) {
                return i;
            }
        } else {
            blk: {
                for (0..buflen) |j| {
                    if (@popCount(buf[j]) > 1) {
                        break :blk;
                    }
                }
                return i;
            }
        }
    }
    unreachable;
}
