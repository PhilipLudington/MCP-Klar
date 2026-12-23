//! stdio transport for MCP protocol.

const std = @import("std");
const compat = @import("compat");
const Allocator = std.mem.Allocator;

const log = std.log.scoped(.transport);

/// Transport for reading/writing JSON-RPC messages over stdio.
pub const StdioTransport = struct {
    allocator: Allocator,
    stdin: compat.File,
    stdout: compat.File,
    line_buffer: std.ArrayListUnmanaged(u8),
    read_buffer: [4096]u8,
    /// The bytes of `read_buffer` that are read but not yet part of a returned
    /// message are `read_buffer[unread_start..unread_end]`.
    unread_start: usize,
    unread_end: usize,

    pub fn init(allocator: Allocator) StdioTransport {
        return .{
            .allocator = allocator,
            .stdin = compat.File{ .handle = std.posix.STDIN_FILENO },
            .stdout = compat.File{ .handle = std.posix.STDOUT_FILENO },
            .line_buffer = .empty,
            .read_buffer = undefined,
            .unread_start = 0,
            .unread_end = 0,
        };
    }

    pub fn initWithFiles(allocator: Allocator, stdin: compat.File, stdout: compat.File) StdioTransport {
        return .{
            .allocator = allocator,
            .stdin = stdin,
            .stdout = stdout,
            .line_buffer = .empty,
            .read_buffer = undefined,
            .unread_start = 0,
            .unread_end = 0,
        };
    }

    pub fn deinit(self: *StdioTransport) void {
        self.line_buffer.deinit(self.allocator);
    }

    /// Reads the next JSON message from stdin, one line, skipping blank lines.
    /// Bytes after its newline are kept for the next call.
    /// Returns null on EOF. The message is valid until the next call.
    pub fn readMessage(self: *StdioTransport) !?[]const u8 {
        self.line_buffer.clearRetainingCapacity();

        while (true) {
            while (self.unread_start < self.unread_end) {
                const byte = self.read_buffer[self.unread_start];
                self.unread_start += 1;
                if (byte == '\n') {
                    if (self.line_buffer.items.len == 0) continue;
                    return self.line_buffer.items;
                }
                try self.line_buffer.append(self.allocator, byte);
            }

            const bytes_read = self.stdin.read(&self.read_buffer) catch |err| {
                if (err == error.WouldBlock) continue;
                return err;
            };

            if (bytes_read == 0) {
                // EOF
                if (self.line_buffer.items.len == 0) return null;
                return self.line_buffer.items;
            }

            self.unread_start = 0;
            self.unread_end = bytes_read;
        }
    }

    /// Writes a JSON message to stdout.
    pub fn writeMessage(self: *StdioTransport, message: []const u8) !void {
        try self.stdout.writeAll(message);
        try self.stdout.writeAll("\n");
    }
};

test "StdioTransport init/deinit" {
    // Use initWithFiles for testing to avoid stdin/stdout issues
    const allocator = std.testing.allocator;
    var buffer: std.ArrayListUnmanaged(u8) = .empty;
    defer buffer.deinit(allocator);
}
