//! End-to-end integration tests for the MCP-Klar server.
//!
//! These tests verify the full MCP protocol communication flow,
//! from JSON-RPC requests to tool execution and response formatting.

const std = @import("std");
const testing = std.testing;

const mcp = @import("mcp");
const config = @import("config");
const utils = @import("utils");
const compat = @import("compat");

const Server = mcp.Server;
const RuntimeConfig = config.RuntimeConfig;
const Router = mcp.router.Router;

// ============================================================================
// MCP Lifecycle Tests
// ============================================================================

test "initialize returns server capabilities" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const alloc = arena.allocator();

    var router = Router.init(alloc);
    defer router.deinit();

    const response = try router.dispatch(alloc, "initialize", null);

    // Should have a result
    const result = response.result orelse return error.TestUnexpectedResult;
    const result_obj = result.object;

    // Check protocol version
    const proto_val = result_obj.get("protocolVersion") orelse return error.TestUnexpectedResult;
    try testing.expectEqualStrings("2024-11-05", proto_val.string);

    // Check server info
    const info_val = result_obj.get("serverInfo") orelse return error.TestUnexpectedResult;
    const info = info_val.object;
    const name_val = info.get("name") orelse return error.TestUnexpectedResult;
    try testing.expectEqualStrings("mcp-klar", name_val.string);
}

test "tools/list returns registered tools" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const alloc = arena.allocator();

    var router = Router.init(alloc);
    defer router.deinit();

    // Register some test handlers
    const dummy_handler = struct {
        fn handle(_: std.mem.Allocator, _: ?std.json.Value) anyerror!std.json.Value {
            return .null;
        }
    }.handle;
    try router.register("test_tool", dummy_handler);

    const response = try router.dispatch(alloc, "tools/list", null);
    const result = response.result orelse return error.TestUnexpectedResult;
    const result_obj = result.object;
    const tools_val = result_obj.get("tools") orelse return error.TestUnexpectedResult;

    try testing.expect(tools_val == .array);
}

test "resources/list returns registered resources" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const alloc = arena.allocator();

    var router = Router.init(alloc);
    defer router.deinit();

    const response = try router.dispatch(alloc, "resources/list", null);
    const result = response.result orelse return error.TestUnexpectedResult;
    const result_obj = result.object;
    const resources_val = result_obj.get("resources") orelse return error.TestUnexpectedResult;

    try testing.expect(resources_val == .array);
}

// ============================================================================
// Error Handling Tests
// ============================================================================

test "unknown method returns error" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const alloc = arena.allocator();

    var router = Router.init(alloc);
    defer router.deinit();

    const response = try router.dispatch(alloc, "unknown/method", null);

    const err = response.@"error" orelse return error.TestUnexpectedResult;
    try testing.expectEqual(@as(i64, -32601), err.code);
    try testing.expectEqualStrings("Unknown method", err.message);
}

test "tools/call with missing params returns error" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const alloc = arena.allocator();

    var router = Router.init(alloc);
    defer router.deinit();

    const response = try router.dispatch(alloc, "tools/call", null);

    const err = response.@"error" orelse return error.TestUnexpectedResult;
    try testing.expectEqual(@as(i64, -32602), err.code);
}

test "tools/call with unknown tool returns error" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const alloc = arena.allocator();

    var router = Router.init(alloc);
    defer router.deinit();

    var params: std.json.ObjectMap = .empty;
    try params.put(alloc, "name", .{ .string = "unknown_tool" });
    const empty_args: std.json.ObjectMap = .empty;
    try params.put(alloc, "arguments", .{ .object = empty_args });

    const response = try router.dispatch(alloc, "tools/call", .{ .object = params });

    const err = response.@"error" orelse return error.TestUnexpectedResult;
    try testing.expectEqual(@as(i64, -32601), err.code);
}

// ============================================================================
// Configuration Tests
// ============================================================================

test "RuntimeConfig parses valid JSON" {
    var runtime_config = RuntimeConfig{
        .allocator = testing.allocator,
        .std_path = null,
        .project_root = ".",
        .source_dirs = &.{},
        .verbose = false,
        .owned_strings = .empty,
    };
    defer runtime_config.deinit();

    const json =
        \\{
        \\  "std_path": "/usr/local/klar/std",
        \\  "verbose": true
        \\}
    ;

    try runtime_config.parseConfigJson(json);

    try testing.expectEqualStrings("/usr/local/klar/std", runtime_config.std_path.?);
    try testing.expect(runtime_config.verbose);
}

test "RuntimeConfig defaults when no config file" {
    var runtime_config = try RuntimeConfig.init(testing.allocator);
    defer runtime_config.deinit();

    // Should use defaults
    try testing.expectEqualStrings(".", runtime_config.project_root);
    try testing.expect(!runtime_config.verbose);
}

// ============================================================================
// Standard Library Tests
// ============================================================================

const compiler = @import("compiler");
const analysis = @import("analysis");

test "parser handles Option type syntax" {
    const source =
        \\fn find(list: List<i32>, value: i32) -> Option<usize> {
        \\    None
        \\}
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    // Should parse without errors
    try testing.expect(tree.root != compiler.ast.null_node);
}

test "parser handles Result type syntax" {
    const source =
        \\fn divide(a: i32, b: i32) -> Result<i32, String> {
        \\    if b == 0 {
        \\        Err("division by zero")
        \\    } else {
        \\        Ok(a / b)
        \\    }
        \\}
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    // Should parse without errors
    try testing.expect(tree.root != compiler.ast.null_node);
}

test "parser handles generic struct with multiple type params" {
    const source =
        \\struct Pair<A, B> {
        \\    first: A,
        \\    second: B
        \\}
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    // Should parse without errors
    try testing.expect(tree.root != compiler.ast.null_node);
}

test "parser handles generic enum" {
    const source =
        \\enum Option<T> {
        \\    Some(T),
        \\    None
        \\}
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    // Should parse without errors
    try testing.expect(tree.root != compiler.ast.null_node);
}

test "parser handles trait definition" {
    const source =
        \\trait Display {
        \\    fn display(self) -> String
        \\}
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    // Should parse without errors
    try testing.expect(tree.root != compiler.ast.null_node);
}

test "parser handles impl with trait" {
    const source =
        \\impl Display for Point {
        \\    fn display(self) -> String {
        \\        "Point"
        \\    }
        \\}
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    // Should parse without errors
    try testing.expect(tree.root != compiler.ast.null_node);
}

test "parser handles method call on generic type" {
    const source =
        \\fn main() {
        \\    let maybe: Option<i32> = Some(42)
        \\    let value = maybe.unwrap_or(0)
        \\}
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    // Should parse without errors
    try testing.expect(tree.root != compiler.ast.null_node);
}

test "parser handles match expression with enum variants" {
    const source =
        \\fn process(opt: Option<i32>) -> i32 {
        \\    match opt {
        \\        Some(n) => n,
        \\        None => 0
        \\    }
        \\}
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    // Should parse without errors
    try testing.expect(tree.root != compiler.ast.null_node);
}

test "checker resolves primitive types" {
    const source =
        \\let x: i32 = 42
        \\let y: bool = true
        \\let z: str = "hello"
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    var checker_inst = try compiler.checker.Checker.init(testing.allocator, &tree);
    defer checker_inst.deinit();

    try checker_inst.check();

    // Should type check without errors
    try testing.expect(!checker_inst.hasErrors());
}

test "checker detects undefined type" {
    const source =
        \\let x: UndefinedType = 42
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    var checker_inst = try compiler.checker.Checker.init(testing.allocator, &tree);
    defer checker_inst.deinit();

    try checker_inst.check();

    // Should have errors for undefined type
    try testing.expect(checker_inst.hasErrors());
}

// ============================================================================
// Advanced Language Feature Tests (from std library)
// ============================================================================

test "parser handles pub use statement" {
    const source =
        \\pub use std.option.Option
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    // Should parse without errors
    try testing.expect(tree.errors.items.len == 0);
}

test "parser handles trait with associated type" {
    const source =
        \\trait Iterator {
        \\    type Item
        \\    fn next(self) -> Option[Self.Item]
        \\}
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    // Should parse without errors
    try testing.expect(tree.errors.items.len == 0);
}

test "parser handles trait inheritance" {
    const source =
        \\trait Ord: Eq {
        \\    fn cmp(self, other: Self) -> Ordering
        \\}
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    // Should parse without errors
    try testing.expect(tree.errors.items.len == 0);
}

test "parser handles where clause on impl" {
    const source =
        \\impl[T, U] T: Into[U]
        \\where U: From[T]
        \\{
        \\    fn into(self) -> U {
        \\        return U.from(self)
        \\    }
        \\}
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    // Should parse without errors
    try testing.expect(tree.errors.items.len == 0);
}

test "parser handles question mark operator" {
    const source =
        \\fn get_value(opt: Option[i32]) -> Option[i32] {
        \\    let x = opt?
        \\    return Some(x + 1)
        \\}
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    // Should parse without errors
    try testing.expect(tree.errors.items.len == 0);
}

test "parser handles while loop" {
    // Note: "while let" is not in reference Klar spec - using regular while loop
    const source =
        \\fn drain() {
        \\    var running: bool = true
        \\    while running {
        \\        process()
        \\    }
        \\}
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    // Should parse without errors
    try testing.expect(tree.errors.items.len == 0);
}

test "parser handles wildcard pattern in for loop" {
    const source =
        \\fn skip_n(n: usize) {
        \\    for _ in 0..n {
        \\        do_something()
        \\    }
        \\}
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    // Should parse without errors
    try testing.expect(tree.errors.items.len == 0);
}

test "parser handles dereference expression" {
    const source =
        \\fn deref_test(ptr: &i32) -> i32 {
        \\    *ptr
        \\}
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    // Should parse without errors
    try testing.expect(tree.errors.items.len == 0);
}

test "parser handles trait with default method implementation" {
    const source =
        \\trait Eq {
        \\    fn eq(self, other: Self) -> bool
        \\
        \\    fn ne(self, other: Self) -> bool {
        \\        return not self.eq(other)
        \\    }
        \\}
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    // Should parse without errors
    try testing.expect(tree.errors.items.len == 0);
}

test "parser handles generic trait" {
    const source =
        \\trait PartialEq[Rhs] {
        \\    fn eq(self, other: Rhs) -> bool
        \\}
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    // Should parse without errors
    try testing.expect(tree.errors.items.len == 0);
}

test "parser handles Self.Item associated type access" {
    const source =
        \\fn get_next(self) -> Option[Self.Item] {
        \\    return None
        \\}
    ;

    var parser = compiler.parser.Parser.init(testing.allocator, source, 0);
    defer parser.deinit();

    var tree = try parser.parse();
    defer tree.deinit();

    // Should parse without errors
    try testing.expect(tree.errors.items.len == 0);
}

// ============================================================================
// Tool Reply Lifetime Tests
//
// The server turns a reply into JSON after the tool has returned, so these
// tests do the same: a reply must not point at anything the tool released.
// ============================================================================

const tools = mcp.tools;

const ToolCase = struct { name: []const u8, handler: mcp.router.ToolHandler };

const all_tools = [_]ToolCase{
    .{ .name = "klar_check", .handler = tools.check.execute },
    .{ .name = "klar_completions", .handler = tools.completions.execute },
    .{ .name = "klar_definition", .handler = tools.definition.execute },
    .{ .name = "klar_hover", .handler = tools.hover.execute },
    .{ .name = "klar_references", .handler = tools.references.execute },
    .{ .name = "klar_symbols", .handler = tools.symbols.execute },
};

/// Overwrites the stack that finished calls used, so that a reply still pointing
/// there fails every time and not only when something else happens to reuse it.
noinline fn overwriteReleasedStack() void {
    var garbage: [64 * 1024]u8 = undefined;
    @memset(&garbage, 0xAA);
    std.mem.doNotOptimizeAway(&garbage);
}

/// Writes a reply as JSON and reads it back, as the server and client do.
fn roundTrip(alloc: std.mem.Allocator, reply: std.json.Value) !std.json.Value {
    overwriteReleasedStack();
    const json = try utils.json.stringifyValue(alloc, reply);
    try testing.expect(std.unicode.utf8ValidateSlice(json));
    return (try std.json.parseFromSlice(std.json.Value, alloc, json, .{})).value;
}

fn replyText(reply: std.json.Value) []const u8 {
    return reply.object.get("content").?.array.items[0].object.get("text").?.string;
}

/// Runs klar_check and returns the reply as the client receives it.
fn checkFile(alloc: std.mem.Allocator, file: []const u8, content: ?[]const u8) !std.json.Value {
    var params: std.json.ObjectMap = .empty;
    try params.put(alloc, "file", .{ .string = file });
    if (content) |c| try params.put(alloc, "content", .{ .string = c });
    return roundTrip(alloc, try tools.check.execute(alloc, .{ .object = params }));
}

/// Every structured message must be the one the text block shows on its line.
fn expectMessagesMatchText(alloc: std.mem.Allocator, reply: std.json.Value) !void {
    const diagnostics = reply.object.get("data").?.object.get("diagnostics").?.array.items;
    try testing.expect(diagnostics.len > 0);
    for (diagnostics) |diagnostic| {
        const d = diagnostic.object;
        const line = try std.fmt.allocPrint(alloc, "{s}:{d}:{d}: {s}: {s}\n", .{
            d.get("file").?.string,
            d.get("line").?.integer,
            d.get("column").?.integer,
            d.get("severity").?.string,
            d.get("message").?.string,
        });
        try testing.expect(std.mem.indexOf(u8, replyText(reply), line) != null);
    }
}

test "klar_check reports the undefined variable in the errors fixture (Bug MK-6HXY)" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const alloc = arena.allocator();

    const reply = try checkFile(alloc, "test/fixtures/errors.kl", null);

    const expected = "test/fixtures/errors.kl:10:5: error: undefined identifier 'unknown_variable'\n";
    try testing.expect(std.mem.indexOf(u8, replyText(reply), expected) != null);
}

test "klar_check messages in data match the text for type errors (Bug MK-WU4S)" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const alloc = arena.allocator();

    const reply = try checkFile(alloc, "x.kl", "fn main() -> i32 { return zz }");

    try expectMessagesMatchText(alloc, reply);
    const first = reply.object.get("data").?.object.get("diagnostics").?.array.items[0];
    try testing.expectEqualStrings("undefined identifier 'zz'", first.object.get("message").?.string);
}

test "klar_check messages in data match the text for parse errors (Bug MK-WU4S)" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const alloc = arena.allocator();

    try expectMessagesMatchText(alloc, try checkFile(alloc, "x.kl", "fn f( {"));
}

test "every tool names the file it could not read (Bug MK-SPTH)" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const alloc = arena.allocator();

    var params: std.json.ObjectMap = .empty;
    try params.put(alloc, "file", .{ .string = "/nope/x.kl" });
    try params.put(alloc, "line", .{ .integer = 1 });
    try params.put(alloc, "column", .{ .integer = 1 });

    for (all_tools) |tool| {
        errdefer std.debug.print("tool: {s}\n", .{tool.name});
        const reply = try roundTrip(alloc, try tool.handler(alloc, .{ .object = params }));
        try testing.expect(reply.object.get("isError").?.bool);
        try testing.expectEqualStrings("Failed to read file '/nope/x.kl': FileNotFound", replyText(reply));
    }
}

test "every tool answers for code nested six scopes deep (Bug MK-D8Y9)" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const alloc = arena.allocator();

    var params: std.json.ObjectMap = .empty;
    try params.put(alloc, "file", .{ .string = "x.kl" });
    try params.put(alloc, "content", .{ .string =
        \\fn f(a: i32) {
        \\    for i in a {
        \\        if true {
        \\            if true {
        \\                if true {
        \\                    a
        \\                }
        \\            }
        \\        }
        \\    }
        \\}
    });
    try params.put(alloc, "line", .{ .integer = 1 });
    try params.put(alloc, "column", .{ .integer = 4 });

    for (all_tools) |tool| {
        errdefer std.debug.print("tool: {s}\n", .{tool.name});
        const reply = try roundTrip(alloc, try tool.handler(alloc, .{ .object = params }));
        if (reply.object.get("isError")) |is_error| try testing.expect(!is_error.bool);
    }

    const check_reply = try roundTrip(alloc, try tools.check.execute(alloc, .{ .object = params }));
    const diagnostics = check_reply.object.get("data").?.object.get("diagnostics").?.array.items;
    try testing.expectEqual(@as(usize, 0), diagnostics.len);
}

test "every tool names a file with a long path it could not read (Bug MK-SPTH)" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const alloc = arena.allocator();

    const long_path = "/nope/" ++ "a/" ** 150 ++ "x.kl";
    var params: std.json.ObjectMap = .empty;
    try params.put(alloc, "file", .{ .string = long_path });
    try params.put(alloc, "line", .{ .integer = 1 });
    try params.put(alloc, "column", .{ .integer = 1 });

    for (all_tools) |tool| {
        errdefer std.debug.print("tool: {s}\n", .{tool.name});
        const reply = try roundTrip(alloc, try tool.handler(alloc, .{ .object = params }));
        try testing.expect(reply.object.get("isError").?.bool);
        try testing.expectEqualStrings("Failed to read file '" ++ long_path ++ "': FileNotFound", replyText(reply));
    }
}

test "klar_completions names the receiver type of a struct (Bug MK-WU4S)" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const alloc = arena.allocator();

    var params: std.json.ObjectMap = .empty;
    try params.put(alloc, "file", .{ .string = "x.kl" });
    try params.put(alloc, "content", .{ .string = "struct Point { x: i32 }\nlet p: Point = Point { x: 1 }\np." });
    try params.put(alloc, "line", .{ .integer = 3 });
    try params.put(alloc, "column", .{ .integer = 3 });

    const reply = try roundTrip(alloc, try tools.completions.execute(alloc, .{ .object = params }));
    try testing.expectEqualStrings("Point", reply.object.get("data").?.object.get("receiver_type").?.string);
}

/// Dispatches a request whose params have the wrong shape and expects a refusal.
fn expectInvalidParams(method: []const u8, params: std.json.Value) !void {
    var router = Router.init(testing.allocator);
    defer router.deinit();

    const response = try router.dispatch(testing.allocator, method, params);
    try testing.expectEqual(mcp.protocol.ErrorCode.invalid_params, response.@"error".?.code);
}

test "router refuses tools/call params that are not an object" {
    try expectInvalidParams("tools/call", .{ .integer = 1 });
}

test "router refuses a tool name that is not a string" {
    var params: std.json.ObjectMap = .empty;
    defer params.deinit(testing.allocator);
    try params.put(testing.allocator, "name", .{ .integer = 1 });

    try expectInvalidParams("tools/call", .{ .object = params });
}

test "router refuses resources/read params that are not an object" {
    try expectInvalidParams("resources/read", .{ .integer = 1 });
}

fn failingTool(_: std.mem.Allocator, _: ?std.json.Value) anyerror!std.json.Value {
    return error.Boom;
}

fn failingResource(_: std.mem.Allocator, _: []const u8) anyerror!std.json.Value {
    return error.Boom;
}

test "router names the tool or resource that failed (Bug MK-SPTH)" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const alloc = arena.allocator();

    var router = Router.init(alloc);
    defer router.deinit();
    try router.register("bad_tool", failingTool);
    try router.registerResource(.{
        .uri = "klar://bad",
        .name = "bad",
        .description = "Always fails",
        .mime_type = "text/plain",
    }, failingResource);

    var call: std.json.ObjectMap = .empty;
    try call.put(alloc, "name", .{ .string = "bad_tool" });
    const tool_response = try router.dispatch(alloc, "tools/call", .{ .object = call });
    const tool_message = try roundTrip(alloc, .{ .string = tool_response.@"error".?.message });
    try testing.expectEqualStrings("Tool 'bad_tool' failed: Boom", tool_message.string);

    var read: std.json.ObjectMap = .empty;
    try read.put(alloc, "uri", .{ .string = "klar://bad" });
    const resource_response = try router.dispatch(alloc, "resources/read", .{ .object = read });
    const resource_message = try roundTrip(alloc, .{ .string = resource_response.@"error".?.message });
    try testing.expectEqualStrings("Resource 'klar://bad' failed: Boom", resource_message.string);
}

// ============================================================================
// Stdio Message Reading Tests
// ============================================================================

/// A pipe already holding `bytes`, with its write end closed.
/// `bytes` must fit in the pipe, since nothing reads while it is filled.
/// Caller closes the returned file.
fn inputPipe(bytes: []const u8) !compat.File {
    var fds: [2]std.posix.fd_t = undefined;
    if (std.c.pipe(&fds) != 0) return error.PipeFailed;
    const write_end = compat.File{ .handle = fds[1] };
    defer write_end.close();
    const read_end = compat.File{ .handle = fds[0] };
    errdefer read_end.close();
    try write_end.writeAll(bytes);
    return read_end;
}

/// Runs a server on `alloc` over `input_text` until its input ends, and returns
/// its replies in order. The replies are allocated in `arena`.
fn serverReplies(alloc: std.mem.Allocator, arena: std.mem.Allocator, input_text: []const u8) ![]std.json.Value {
    const input = try inputPipe(input_text);
    defer input.close();

    var fds: [2]std.posix.fd_t = undefined;
    if (std.c.pipe(&fds) != 0) return error.PipeFailed;
    const reply_pipe = compat.File{ .handle = fds[0] };
    defer reply_pipe.close();
    const output = compat.File{ .handle = fds[1] };

    {
        defer output.close();
        var runtime_config = try RuntimeConfig.init(alloc);
        defer runtime_config.deinit();
        var server = try Server.init(alloc, &runtime_config);
        defer server.deinit();
        server.transport = mcp.transport.StdioTransport.initWithFiles(alloc, input, output);
        try server.run();
    }

    var replies: std.ArrayListUnmanaged(std.json.Value) = .empty;
    const reply_text = try reply_pipe.readToEndAlloc(arena, 1024 * 1024);
    var lines = std.mem.tokenizeScalar(u8, reply_text, '\n');
    while (lines.next()) |line| {
        try replies.append(arena, try std.json.parseFromSliceLeaky(std.json.Value, arena, line, .{}));
    }
    return replies.items;
}

test "server answers every request that arrives in one write, in order (Bug MK-ZXD5)" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const alloc = arena.allocator();

    const replies = try serverReplies(alloc, alloc,
        \\{"jsonrpc":"2.0","id":1,"method":"initialize","params":{}}
        \\{"jsonrpc":"2.0","method":"notifications/initialized"}
        \\{"jsonrpc":"2.0","id":2,"method":"tools/list"}
        \\
    );

    // Only replies with an id answer a request; the notification has none.
    var answered: std.ArrayListUnmanaged(i64) = .empty;
    for (replies) |reply| {
        const id = reply.object.get("id") orelse continue;
        if (id != .integer) continue;
        try testing.expect(reply.object.get("result") != null);
        try answered.append(alloc, id.integer);
    }
    try testing.expectEqualSlices(i64, &.{ 1, 2 }, answered.items);
}

test "transport returns every message whole when reads split them (Bug MK-ZXD5)" {
    // The first message is longer than one read, so the second read holds its
    // end, a blank line and both later messages. The last has no newline.
    const long_message = "a" ** 5000;
    const input = try inputPipe(long_message ++ "\n\nsecond\nlast");
    defer input.close();

    var stdio = mcp.transport.StdioTransport.initWithFiles(testing.allocator, input, input);
    defer stdio.deinit();

    for ([_][]const u8{ long_message, "second", "last" }) |expected| {
        const message = try stdio.readMessage() orelse return error.TestUnexpectedResult;
        try testing.expectEqualStrings(expected, message);
    }
    try testing.expectEqual(@as(?[]const u8, null), try stdio.readMessage());
}

// ============================================================================
// Message Validation Tests
// ============================================================================

test "server refuses a message of the wrong shape and keeps running (Bug MK-BXAK)" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const alloc = arena.allocator();

    // `id` is the id the reply must carry, as JSON text.
    const cases = [_]struct { message: []const u8, id: []const u8 }{
        .{ .message = "[1]", .id = "null" },
        .{ .message = "1", .id = "null" },
        .{ .message = "\"tools/list\"", .id = "null" },
        .{ .message = "null", .id = "null" },
        .{ .message = "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":1}", .id = "1" },
        .{ .message = "{\"jsonrpc\":\"2.0\",\"id\":\"a\",\"method\":null}", .id = "\"a\"" },
        .{ .message = "{\"jsonrpc\":\"2.0\",\"method\":[]}", .id = "null" },
        .{ .message = "{\"jsonrpc\":\"2.0\",\"id\":3}", .id = "3" },
    };

    // A valid request behind each one shows the server still running.
    var input: std.ArrayListUnmanaged(u8) = .empty;
    for (cases) |case| {
        try input.appendSlice(alloc, case.message);
        try input.appendSlice(alloc, "\n{\"jsonrpc\":\"2.0\",\"id\":99,\"method\":\"initialize\"}\n");
    }
    const replies = try serverReplies(alloc, alloc, input.items);
    try testing.expectEqual(2 * cases.len, replies.len);

    for (cases, 0..) |case, i| {
        const refusal = replies[2 * i].object;
        try testing.expectEqual(@as(i64, -32600), refusal.get("error").?.object.get("code").?.integer);
        const id_text = try utils.json.stringifyValue(alloc, refusal.get("id").?);
        try testing.expectEqualStrings(case.id, id_text);

        const answer = replies[2 * i + 1].object;
        try testing.expectEqual(@as(i64, 99), answer.get("id").?.integer);
        try testing.expect(answer.get("result") != null);
    }
}

test "server frees every reply after sending it (Debt MK-9M4Z)" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();

    // The server runs on the testing allocator, which fails the test on a leak.
    const replies = try serverReplies(testing.allocator, arena.allocator(),
        \\{"jsonrpc":"2.0","id":1,"method":"initialize"}
        \\{"jsonrpc":"2.0","id":2,"method":"tools/list"}
        \\{"jsonrpc":"2.0","id":3,"method":"resources/list"}
        \\{"jsonrpc":"2.0","id":4,"method":"tools/call","params":{"name":"klar_check","arguments":{"file":"a.kl","content":"fn main() -> i32 { return x }"}}}
        \\{"jsonrpc":"2.0","id":5,"method":"tools/call","params":{"name":"klar_symbols","arguments":{"file":"a.kl","content":"fn main() -> i32 { return 0 }"}}}
        \\{"jsonrpc":"2.0","id":6,"method":"resources/read","params":{"uri":"klar://project/structure"}}
        \\{"jsonrpc":"2.0","id":7,"method":"nope"}
        \\{"jsonrpc":"2.0","id":8}
        \\not json
        \\
    );
    try testing.expectEqual(@as(usize, 9), replies.len);
    for (replies[0..6]) |reply| try testing.expect(reply.object.get("result") != null);
    for (replies[6..]) |reply| try testing.expect(reply.object.get("error") != null);
}
