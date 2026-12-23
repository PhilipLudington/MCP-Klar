//! Helper module for tools to get cached analysis results.
//!
//! This module provides a simpler interface for tools to get parsed and
//! analyzed documents, using a thread-local cache for better performance
//! without requiring changes to the tool handler signature.

const std = @import("std");
const compat = @import("compat");
const Allocator = std.mem.Allocator;
const parser_mod = @import("compiler").parser;
const checker_mod = @import("compiler").checker;
const ast_mod = @import("compiler").ast;

const Parser = parser_mod.Parser;
const Checker = checker_mod.Checker;
const Ast = ast_mod.Ast;

/// Result of parsing or analyzing a document.
///
/// The AST and the checker live on the heap: the checker holds a pointer to the
/// AST, so neither may move when this struct is returned or copied.
pub const AnalysisResult = struct {
    allocator: Allocator,

    /// The parsed AST. Valid until deinit.
    ast: *Ast,

    /// The type checker with analysis results. Valid until deinit.
    /// Null if only parsing was requested.
    checker: ?*Checker,

    /// Whether this result came from cache (for monitoring).
    from_cache: bool,

    pub fn deinit(self: *AnalysisResult) void {
        if (self.checker) |c| {
            c.deinit();
            self.allocator.destroy(c);
        }
        self.ast.deinit();
        self.allocator.destroy(self.ast);
        self.* = undefined;
    }
};

/// Parse a document and optionally type-check it.
/// Returns a result that the caller owns and must deinit.
pub fn analyzeDocument(
    allocator: Allocator,
    file_path: []const u8,
    content: []const u8,
    include_checking: bool,
) !AnalysisResult {
    _ = file_path; // Could use for error messages in future.

    // Parse the content.
    var p = Parser.init(allocator, content, 0);
    defer p.deinit();

    const ast = try allocator.create(Ast);
    errdefer allocator.destroy(ast);
    ast.* = try p.parse();
    errdefer ast.deinit();

    var result = AnalysisResult{
        .allocator = allocator,
        .ast = ast,
        .checker = null,
        .from_cache = false,
    };

    if (include_checking) {
        const checker = try allocator.create(Checker);
        errdefer allocator.destroy(checker);
        checker.* = try Checker.init(allocator, ast);
        errdefer checker.deinit();

        try checker.check();

        result.checker = checker;
    }

    return result;
}

/// Source content result.
pub const SourceContent = struct {
    content: []const u8,
    owned: bool,

    pub fn deinit(self: *SourceContent, allocator: Allocator) void {
        if (self.owned) {
            allocator.free(self.content);
        }
        self.* = undefined;
    }
};

/// Get source content either from the content parameter or by reading the file.
/// Caller owns the returned slice if it was allocated (when reading from file).
pub fn getSourceContent(
    allocator: Allocator,
    file_path: []const u8,
    content_override: ?[]const u8,
) !SourceContent {
    if (content_override) |content| {
        return .{ .content = content, .owned = false };
    }

    // Read from file.
    const file_content = compat.cwd().readFileAlloc(allocator, file_path, 10 * 1024 * 1024) catch |err| {
        return err;
    };

    return .{ .content = file_content, .owned = true };
}

// === Tests ===

test "analyzeDocument parses valid code" {
    const allocator = std.testing.allocator;
    const content = "let x = 42";

    var result = try analyzeDocument(allocator, "test.kl", content, false);
    defer result.deinit();

    try std.testing.expect(result.ast.root != ast_mod.null_node);
    try std.testing.expect(result.checker == null);
    try std.testing.expect(!result.from_cache);
}

test "analyzeDocument with type checking" {
    const allocator = std.testing.allocator;
    const content = "let x = 42";

    var result = try analyzeDocument(allocator, "test.kl", content, true);
    defer result.deinit();

    try std.testing.expect(result.checker != null);
    try std.testing.expect(!result.checker.?.hasErrors());
}

test "analyzeDocument with type error" {
    const allocator = std.testing.allocator;
    const content = "let x: bool = 42";

    var result = try analyzeDocument(allocator, "test.kl", content, true);
    defer result.deinit();

    try std.testing.expect(result.checker != null);
    try std.testing.expect(result.checker.?.hasErrors());
}

test "getSourceContent with override" {
    const allocator = std.testing.allocator;
    const content = "test content";

    var source = try getSourceContent(allocator, "test.kl", content);
    defer source.deinit(allocator);

    try std.testing.expectEqualStrings(content, source.content);
    try std.testing.expect(!source.owned);
}
