const std = @import("std");
const Writer = std.Io.Writer;

const Result = @import("main.zig").Result;

const Button = union(enum) {
    normal: u8,
    times: u8,
    div: u8,
    to: struct { from: u8, to: u8 },
    oct: void,

    const Self = @This();

    pub fn format(self: *const Self, w: *Writer) Writer.Error!void {
        switch (self.*) {
            .normal => |digit| {
                return w.print("[{}]", .{digit});
            },
            .times => |digit| {
                return w.print("[*{}]", .{digit});
            },
            .div => |digit| {
                if (digit == 10) {
                    return w.print("[bksp]", .{});
                } else {
                    return w.print("[/{}]", .{digit});
                }
            },
            .to => |to| {
                return w.print("[{}->{}]", .{ to.from, to.to });
            },
            .oct => {
                return w.print("[oct]", .{});
            },
        }
    }
};

pub fn solution(input: []u8, alloc: std.mem.Allocator) !Result {
    var buttons = std.ArrayList(Button).empty;
    defer buttons.deinit(alloc);

    const trimmed = std.mem.trimEnd(u8, input, "\n");

    var split_input = std.mem.splitScalar(u8, trimmed, ' ');
    while (split_input.next()) |button| {
        const inside_brackets = button[1 .. button.len - 1];
        if (inside_brackets[0] == '*') {
            try buttons.append(alloc, .{ .times = inside_brackets[1] - '0' });
        } else if (inside_brackets[0] == '/') {
            try buttons.append(alloc, .{ .div = inside_brackets[1] - '0' });
        } else if (inside_brackets.len == 1) {
            try buttons.append(alloc, .{ .normal = inside_brackets[0] - '0' });
        } else if (inside_brackets[1] == '-') {
            try buttons.append(alloc, .{ .to = .{ .from = inside_brackets[0] - '0', .to = inside_brackets[3] - '0' } });
        } else if (std.mem.eql(u8, inside_brackets, "oct")) {
            try buttons.append(alloc, .{ .oct = {} });
        } else if (std.mem.eql(u8, inside_brackets, "bksp")) {
            try buttons.append(alloc, .{ .div = 10 });
        } else {
            std.debug.print("`{s}`\n", .{button});
            return error.InvalidInput;
        }
    }

    return .{ .first = try run(alloc, buttons.items, 3), .second = try run(alloc, buttons.items, std.math.maxInt(usize)) };
}

pub fn update(value: u32, button: Button) u32 {
    switch (button) {
        .normal => |digit| {
            return value * 10 + digit;
        },
        .times => |digit| {
            return value * digit;
        },
        .div => |digit| {
            return value / digit;
        },
        .to => |to| {
            var value_copy = value;
            var ret_value = value;

            if (value == 0 and to.from == 0) {
                return to.to;
            }

            var pow: u32 = 1;
            while (value_copy > 0) : (pow *= 10) {
                const digit = value_copy % 10;
                value_copy /= 10;

                if (digit == to.from) {
                    ret_value -= to.from * pow;
                    ret_value += to.to * pow;
                }
            }
            return ret_value;
        },
        .oct => {
            var value_copy = value;
            var ret_value: u32 = 0;

            var pow: u32 = 1;
            while (value_copy > 0) : (pow *= 10) {
                const digit = value_copy % 8;
                value_copy /= 8;

                ret_value += digit * pow;
            }

            return ret_value;
        },
    }
}

fn run(alloc: std.mem.Allocator, buttons: []Button, max_iters: usize) !u32 {
    var nums = std.AutoHashMap(u32, void).init(alloc);
    defer nums.deinit();

    try nums.put(0, {});

    for (0..max_iters) |_| {
        const start_size = nums.count();

        var new_numbers = try std.ArrayList(u32).initCapacity(alloc, nums.count() * buttons.len);
        defer new_numbers.deinit(alloc);

        var iter = nums.keyIterator();
        while (iter.next()) |value| {
            for (buttons) |button| {
                const next_value = update(value.*, button);

                if (next_value < 10000) {
                    try new_numbers.append(alloc, next_value);
                }
            }
        }

        for (new_numbers.items) |value| {
            try nums.put(value, {});
        }

        const end_size = nums.count();

        if (start_size == end_size) {
            break;
        }
    }

    var result: u32 = 0;
    var iter = nums.keyIterator();
    while (iter.next()) |key| {
        result += key.*;
    }
    return result;
}
