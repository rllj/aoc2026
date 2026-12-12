const std = @import("std");
const mem = std.mem;

pub fn main(init: std.process.Init) !void {
    const input = @embedFile("./input04.txt");
    var line_iter = mem.splitScalar(u8, input, '\n');

    var one_line: std.ArrayList(u8) = try .initCapacity(init.arena.allocator(), 256 * 1024);

    var sum: usize = 0;
    while (line_iter.next()) |line| {
        if (line.len == 0 or line[0] == '\n') break;
        one_line.appendSliceAssumeCapacity(line);
        sum += solve(line);
    }
    std.debug.print("Part 1: {}\n", .{sum});
    std.debug.print("Part 2: {}\n", .{solve(one_line.items)});
}

fn solve(line: []const u8) usize {
    outer: for (1..line.len) |i| {
        for (0..i) |j| {
            var match: u8 = '?';
            var pos = j;
            while (pos < line.len) : (pos += i) {
                const c = line[pos];
                if (c == '?') continue;
                if (match == '?') {
                    match = c;
                } else if (c != match) {
                    continue :outer;
                }
            }
        }
        return i;
    }
    return line.len;
}
