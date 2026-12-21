const std = @import("std");
const Io = std.Io;

pub fn main(init: std.process.Init) !void {
    const gpa = init.gpa;

    var args = try init.minimal.args.iterateAllocator(gpa);
    defer args.deinit();
    _ = args.skip(); // skip program name

    if (args.next()) |day_number| {
        const day = try std.fmt.parseInt(usize, day_number, 10);

        const max_day = days.len;
        if (day > max_day) {
            var buffer: [1024]u8 = undefined;
            var stderr = std.Io.File.stderr().writer(init.io, &buffer);
            try stderr.interface.print("Day cannot be greater than {}.", .{max_day});
            try stderr.interface.flush();
            return error.DayTooLarge;
        }

        var buffer: [1024]u8 = undefined;
        var stdout = std.Io.File.stdout().writer(init.io, &buffer);
        try stdout.interface.print("Doing day {}\n", .{day});
        try stdout.interface.flush();
    } else {
        var buffer: [1024]u8 = undefined;
        var stderr = std.Io.File.stderr().writer(init.io, &buffer);
        try stderr.interface.writeAll("Must provide a day as a CLI argument.\n");
        try stderr.interface.flush();
        return error.NoDay;
    }
}

const days = [_]fn () Result{};

const Result = struct {
    first: u64,
    second: u64,
};
