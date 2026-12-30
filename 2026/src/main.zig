const std = @import("std");
const Io = std.Io;

pub fn main(init: std.process.Init) !void {
    const gpa = init.gpa;

    var args = try init.minimal.args.iterateAllocator(gpa);
    defer args.deinit();
    _ = args.skip(); // skip program name

    if (args.next()) |day_number| {
        const day = try std.fmt.parseInt(u8, day_number, 10);

        const max_day = days.len;
        if (day > max_day) {
            var buffer: [256]u8 = undefined;
            var stderr = std.Io.File.stderr().writer(init.io, &buffer);
            try stderr.interface.print("Day cannot be greater than {}.", .{max_day});
            try stderr.interface.flush();
            return error.DayTooLarge;
        }

        var buffer: [256]u8 = undefined;
        var stdout = std.Io.File.stdout().writer(init.io, &buffer);
        try stdout.interface.print("Doing day {}\n", .{day});
        try stdout.interface.flush();

        var path_buffer: [256]u8 = undefined;
        const data_path = try std.mem.print(&path_buffer, "data/day{:02}.txt", .{day});
        const input = try Io.Dir.cwd().readFileAlloc(init.io, data_path, gpa, .unlimited);
        defer gpa.free(input);

        const result = try days[day - 1](input, gpa);

        try stdout.interface.print("({}, {})\n", .{ result.first, result.second });
        try stdout.interface.flush();
    } else {
        var buffer: [256]u8 = undefined;
        var stderr = std.Io.File.stderr().writer(init.io, &buffer);
        try stderr.interface.writeAll("Must provide a day as a CLI argument.\n");
        try stderr.interface.flush();
        return error.NoDay;
    }
}

const days = [_]*const fn ([]u8, std.mem.Allocator) anyerror!Result{
    @import("day01.zig").solution,
    @import("day02.zig").solution,
    @import("day03.zig").solution,
    @import("day04.zig").solution,
    @import("day05.zig").solution,
    @import("day06.zig").solution,
};

pub const Result = struct {
    first: u64,
    second: u64,
};
