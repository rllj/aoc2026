const std = @import("std");

const Tree = packed struct(u16) {
    x: u8,
    y: u8,
};

pub fn main(init: std.process.Init) void {
    var set: [65536]bool = @splat(false);
    var trees = std.ArrayList(Tree).initCapacity(init.arena.allocator(), 2048) catch unreachable;

    const input = @embedFile("input03.txt");
    var line_iterator = std.mem.splitScalar(u8, input, '\n');
    var y: u8 = 0;
    while (line_iterator.next()) |line| {
        for (line, 0..) |c, x| {
            if (c == '#') {
                const tree: Tree = .{ .x = @truncate(x), .y = @truncate(y) };
                trees.appendAssumeCapacity(tree);
                set[@backingInt(tree)] = true;
            }
        }
        y += 1;
    }

    var cnt: usize = 0;
    for (0..trees.items.len) |i| {
        for (i + 1..trees.items.len) |j| {
            const a = trees.items[i];
            const b = trees.items[j];

            if (b.x <= a.x or b.y < a.y) continue;

            const dx = b.x - a.x;
            const dy = b.y - a.y;

            const cx, const ocx = @subWithOverflow(a.x, dy);
            const cy, const ocy = @addWithOverflow(a.y, dx);
            const ex, const odx = @subWithOverflow(b.x, dy);
            const ey, const ody = @addWithOverflow(b.y, dx);
            if (ocx | ocy | odx | ody == 1) continue;

            const c: Tree = .{ .x = cx, .y = cy };
            const e: Tree = .{ .x = ex, .y = ey };
            if (set[@backingInt(c)] and set[@backingInt(e)]) cnt += 1;
        }
    }
    std.debug.print("Part two: {}\n", .{cnt});
}
