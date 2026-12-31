const std = @import("std");

const Result = @import("main.zig").Result;

pub fn solution(input: []u8, alloc: std.mem.Allocator) !Result {
    var connections = std.AutoHashMap(u32, [4]?u32).init(alloc);
    defer connections.deinit();

    {
        var lines = std.mem.splitScalar(u8, input, '\n');
        while (lines.next()) |line| {
            if (line.len == 0) {
                break;
            }

            const dash_index = std.mem.findScalar(u8, line, '-') orelse return error.InvalidInput;
            const initial_id = try std.fmt.parseInt(u32, line[0..dash_index], 10);

            var connection_iter = std.mem.splitScalar(u8, line[dash_index + 1 ..], ',');

            while (connection_iter.next()) |id| {
                const parsed_id = try std.fmt.parseInt(u32, id, 10);

                {
                    const entry1 = try connections.getOrPutValue(initial_id, @splat(null));
                    for (entry1.value_ptr) |*value| {
                        if (value.* == null) {
                            value.* = parsed_id;
                            break;
                        }
                    }
                }

                {
                    const entry2 = try connections.getOrPutValue(parsed_id, @splat(null));
                    for (entry2.value_ptr) |*value| {
                        if (value.* == null) {
                            value.* = initial_id;
                            break;
                        }
                    }
                }
            }
        }
    }

    // Part 1
    const first = blk: {
        var first_corner: u32 = undefined;

        { // Find a corner. Doesn't matter which one
            var iter = connections.iterator();
            while (iter.next()) |item| {
                if (item.value_ptr[2] == null) {
                    first_corner = item.key_ptr.*;
                    break;
                }
            }
        }

        var previous_ids = std.ArrayList(u32).empty;
        errdefer previous_ids.deinit(alloc);
        var ids_to_check = std.ArrayList(u32).empty;
        errdefer ids_to_check.deinit(alloc);

        try ids_to_check.append(alloc, first_corner);

        var second_corner: u32 = undefined;

        var first_diagonal = std.ArrayList(u32).empty;
        defer first_diagonal.deinit(alloc);

        first: while (true) {
            var next_ids_to_check = std.ArrayList(u32).empty;
            errdefer next_ids_to_check.deinit(alloc);
            for (ids_to_check.items) |id| {
                const neighbors = connections.get(id) orelse return error.MissingId;
                for (neighbors) |n| {
                    if (n) |nn| {
                        if (std.mem.containsAtLeastScalar(u32, previous_ids.items, nn, 1)) {
                            continue;
                        } else if (!std.mem.containsAtLeastScalar(u32, next_ids_to_check.items, nn, 1)) {
                            try next_ids_to_check.append(alloc, nn);
                        }
                    } else {
                        break;
                    }
                }
            }

            // Check if we found another corner.
            for (next_ids_to_check.items) |id| {
                const neighbors = connections.get(id) orelse return error.MissingId;
                if (neighbors[2] == null) {
                    second_corner = id;
                    first_diagonal = next_ids_to_check;
                    previous_ids.deinit(alloc);
                    ids_to_check.deinit(alloc);
                    break :first;
                }
            }

            previous_ids.deinit(alloc);
            previous_ids = ids_to_check;
            ids_to_check = next_ids_to_check;
        }

        previous_ids = std.ArrayList(u32).empty;
        ids_to_check = std.ArrayList(u32).empty;
        try ids_to_check.append(alloc, second_corner);

        var second_diagonal = std.ArrayList(u32).empty;
        defer second_diagonal.deinit(alloc);

        second: while (true) {
            var next_ids_to_check = std.ArrayList(u32).empty;
            errdefer next_ids_to_check.deinit(alloc);
            for (ids_to_check.items) |id| {
                const neighbors = connections.get(id) orelse return error.MissingId;
                for (neighbors) |n| {
                    if (n) |nn| {
                        if (std.mem.containsAtLeastScalar(u32, previous_ids.items, nn, 1)) {
                            continue;
                        } else if (!std.mem.containsAtLeastScalar(u32, next_ids_to_check.items, nn, 1)) {
                            try next_ids_to_check.append(alloc, nn);
                        }
                    } else {
                        break;
                    }
                }
            }

            // Check if we found another corner.
            for (next_ids_to_check.items) |id| {
                if (id == first_corner) {
                    second_diagonal = next_ids_to_check;
                    previous_ids.deinit(alloc);
                    ids_to_check.deinit(alloc);
                    break :second;
                }
            }

            previous_ids.deinit(alloc);
            previous_ids = ids_to_check;
            ids_to_check = next_ids_to_check;
        }

        for (first_diagonal.items) |id1| {
            if (std.mem.containsAtLeastScalar(u32, second_diagonal.items, id1, 1)) {
                break :blk id1;
            }
        }
        return error.NoMatchFound;
    };

    // Part 2
    {
        var first_corner: u32 = undefined;

        { // Find a corner. Doesn't matter which one
            var iter = connections.iterator();
            while (iter.next()) |item| {
                if (item.value_ptr[2] == null) {
                    first_corner = item.key_ptr.*;
                    break;
                }
            }
        }

        var previous_ids = std.ArrayList(u32).empty;
        errdefer previous_ids.deinit(alloc);
        var ids_to_check = std.ArrayList(u32).empty;
        errdefer ids_to_check.deinit(alloc);

        try ids_to_check.append(alloc, first_corner);

        var second_corner: ?u32 = null;

        var coords: struct { one: [2]i32, two: [2]i32, @"2026": [2]i32 } = undefined;

        var i: i32 = 0;
        var num_hits: u2 = 0;
        while (ids_to_check.items.len > 0 or num_hits < 3) : (i += 1) {
            var next_ids_to_check = std.ArrayList(u32).empty;
            errdefer next_ids_to_check.deinit(alloc);
            for (ids_to_check.items) |id| {
                switch (id) {
                    1 => {
                        coords.one[0] = i;
                        num_hits += 1;
                    },
                    2 => {
                        coords.two[0] = i;
                        num_hits += 1;
                    },
                    2026 => {
                        coords.@"2026"[0] = i;
                        num_hits += 1;
                    },
                    else => {},
                }

                const neighbors = connections.get(id) orelse return error.MissingId;
                for (neighbors) |n| {
                    if (n) |nn| {
                        if (std.mem.containsAtLeastScalar(u32, previous_ids.items, nn, 1)) {
                            continue;
                        } else if (!std.mem.containsAtLeastScalar(u32, next_ids_to_check.items, nn, 1)) {
                            try next_ids_to_check.append(alloc, nn);
                        }
                    } else {
                        break;
                    }
                }
            }

            if (second_corner == null) {
                // Check if we found another corner.
                for (next_ids_to_check.items) |id| {
                    const neighbors = connections.get(id) orelse return error.MissingId;
                    if (neighbors[2] == null) {
                        second_corner = id;
                    }
                }
            }

            previous_ids.deinit(alloc);
            previous_ids = ids_to_check;
            ids_to_check = next_ids_to_check;
        }

        previous_ids.deinit(alloc);
        previous_ids = std.ArrayList(u32).empty;
        ids_to_check.deinit(alloc);
        ids_to_check = std.ArrayList(u32).empty;
        try ids_to_check.append(alloc, second_corner orelse return error.MissingId);

        i = 0;
        num_hits = 0;
        while (ids_to_check.items.len > 0 or num_hits < 3) : (i += 1) {
            var next_ids_to_check = std.ArrayList(u32).empty;
            errdefer next_ids_to_check.deinit(alloc);
            for (ids_to_check.items) |id| {
                switch (id) {
                    1 => {
                        coords.one[1] = i;
                        num_hits += 1;
                    },
                    2 => {
                        coords.two[1] = i;
                        num_hits += 1;
                    },
                    2026 => {
                        coords.@"2026"[1] = i;
                        num_hits += 1;
                    },
                    else => {},
                }

                const neighbors = connections.get(id) orelse return error.MissingId;
                for (neighbors) |n| {
                    if (n) |nn| {
                        if (std.mem.containsAtLeastScalar(u32, previous_ids.items, nn, 1)) {
                            continue;
                        } else if (!std.mem.containsAtLeastScalar(u32, next_ids_to_check.items, nn, 1)) {
                            try next_ids_to_check.append(alloc, nn);
                        }
                    } else {
                        break;
                    }
                }
            }

            previous_ids.deinit(alloc);
            previous_ids = ids_to_check;
            ids_to_check = next_ids_to_check;
        }

        previous_ids.deinit(alloc);
        ids_to_check.deinit(alloc);

        { // rectangularize coordinates.
            const side_length = std.math.sqrt(connections.count());
            const ti = @typeInfo(@TypeOf(coords)).@"struct";
            const fields = ti.field_names;

            inline for (fields) |field| {
                const c = &@field(coords, field);
                const original_coords = c.*;
                c[0] = @divExact(original_coords[0] + side_length - original_coords[1] - 1, 2);
                c[1] = @divExact(original_coords[0] + original_coords[1] + 1 - side_length, 2);
            }
        }

        {
            const target_one_c = [_]comptime_int{ 47, 30 };
            const target_two_c = [_]comptime_int{ 29, 59 };

            var one_c = coords.one;
            var two_c = coords.two;

            const swap_xy = @abs(one_c[0] - two_c[0]) != @abs(target_one_c[0] - target_two_c[0]);
            if (swap_xy) {
                std.mem.swap(i32, &one_c[0], &one_c[1]);
                std.mem.swap(i32, &two_c[0], &two_c[1]);
            }
            const negate_x = (one_c[0] - two_c[0]) == -(target_one_c[0] - target_two_c[0]);
            const negate_y = (one_c[1] - two_c[1]) == -(target_one_c[1] - target_two_c[1]);

            const dx = target_one_c[0] - one_c[0];
            const dy = target_one_c[1] - one_c[1];

            var coord_2026 = coords.@"2026";
            if (swap_xy) {
                std.mem.swap(i32, &coord_2026[0], &coord_2026[1]);
            }
            if (negate_x) {
                coord_2026[0] = -(coord_2026[0] - one_c[0]) + one_c[0];
            }
            if (negate_y) {
                coord_2026[1] = -(coord_2026[1] - one_c[1]) + one_c[1];
            }
            coord_2026[0] += dx;
            coord_2026[1] += dy;

            var buffer: [256]u8 = undefined;
            var io = std.Io.Threaded.init_single_threaded;
            var stdout = std.Io.File.stdout().writer(io.io(), &buffer);
            try stdout.interface.print("Special pt. 2 answer: {},{}\n", .{ coord_2026[0], coord_2026[1] });
            try stdout.flush();
        }
    }

    return .{ .first = first, .second = 0 };
}
