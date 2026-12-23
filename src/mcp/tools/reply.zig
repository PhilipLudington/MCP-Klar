//! Shared builders for tool replies.
//!
//! The server turns a reply into JSON after the tool has returned, so a reply
//! may only hold strings that are static, copied with the tool's allocator, or
//! borrowed from the request, which the server keeps until the reply is sent.

const std = @import("std");
const Allocator = std.mem.Allocator;

/// Builds a tool error reply. The message is copied, so it may be a stack buffer.
pub fn makeErrorResponse(allocator: Allocator, message: []const u8) !std.json.Value {
    const text = try allocator.dupe(u8, message);

    var content_arr = std.json.Array.init(allocator);
    var content_obj = @as(std.json.ObjectMap, .empty);
    try content_obj.put(allocator, "type", .{ .string = "text" });
    try content_obj.put(allocator, "text", .{ .string = text });
    try content_arr.append(.{ .object = content_obj });

    var outer = @as(std.json.ObjectMap, .empty);
    try outer.put(allocator, "content", .{ .array = content_arr });
    try outer.put(allocator, "isError", .{ .bool = true });

    return .{ .object = outer };
}

/// Builds the reply for a file the tool could not read. The path may be any length.
pub fn makeReadErrorResponse(allocator: Allocator, file_path: []const u8, err: anyerror) !std.json.Value {
    const message = try std.fmt.allocPrint(allocator, "Failed to read file '{s}': {s}", .{ file_path, @errorName(err) });
    defer allocator.free(message);
    return makeErrorResponse(allocator, message);
}
