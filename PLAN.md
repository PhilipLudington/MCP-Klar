# Klar MCP Server Implementation Plan
<!-- format: plan 1 -->

> Zig-based MCP server providing Klar language intelligence to Claude Code

## Next Up

**Blocks when:** Claude Code, the server's one client, would hit it through one of the server's tools or resources.

- [x] MK-PCZE Tool reply lifetime — Bugs MK-6HXY, MK-WU4S, MK-SPTH: `klar_check` crashes the server on ordinary files, and replies carry garbage text, because results and replies point at memory that has already been released; `analyzeDocument` returns storage that stays valid, and a reply owns its strings. (crash; found 2026-12-23 trying MK-9M2J)
  Error text covers every copy, all six tools and the router's two messages, not only `klar_check`'s. (rule: continue-plan § rule 4, Copies)
  The checker's own dead scope pointers are a different code path, so they are Bug MK-D8Y9 with a line of its own. (rule: plan-format.md § Next Up, a line names a system)
  Copied strings use the allocator the tool was given, like the rest of the reply; freeing whole replies is Debt MK-9M4Z. (builder's choice)
  Verified by: the steps to reproduce in the three bug entries — answer key: their **Expected** lines, and `DESIGN.md` § Graceful Degradation
  Reviewed: 2026-12-23 3e286a50 (gaps 3, Philip 0)
- [x] MK-DEQH Checker scope storage — Bug MK-D8Y9: code nested six scopes deep crashes every tool that type-checks, because scopes point at parents inside a list that moves when it grows. (crash; found 2026-12-23 reviewing MK-PCZE)
  Each scope is allocated on its own and the list holds pointers to them; a closed scope is still removed and freed, so the tools list the same scopes as before. (builder's choice)
  Verified by: the steps to reproduce in the bug entry — answer key: its **Expected** line
  Reviewed: 2026-12-23 453404a5 (gaps 1, Philip 0)
- [x] MK-NPSA stdio message reading — Bug MK-ZXD5: `readMessage` drops every message after the first in one read, so the client waits forever for the answer. (hang; found 2026-12-23 trying MK-9M2J)
  Verified by: the steps to reproduce in the bug entry — answer key: its **Expected** line
  Reviewed: 2026-12-23 7cd4b06b (gaps 0, Philip 0)
- [x] MK-TA62 Message validation — Bug MK-BXAK: `handleMessage` in `src/mcp/server.zig` crashes on a message that is not an object, or whose method is not a string. (crash; found: qa-review 2026-12-23)
  The error reply carries the request's `id` whenever the message has one the server can read, "Missing method" included; otherwise `null`. (rule: DESIGN.md § Transport, JSON-RPC 2.0 § 5 "Response object")
  The two new messages follow the wording of the existing ones, "Missing method" and "Params must be an object". (builder's choice)
  Verified by: the steps to reproduce in the bug entry — answer key: its **Expected** line
  Reviewed: 2026-12-23 2357b1d9 (gaps 2, Philip 0)
- [ ] MK-4ART Server main loop — Bug MK-9CQ7: `Server.run` in `src/mcp/server.zig` retries a failing input forever, using a full core and flooding the log. (hang; found: qa-review 2026-12-23)
  Verified by: the steps to reproduce in the bug entry — answer key: its **Expected** line
- [ ] MK-Q6RH Parser node lists — Bug MK-YJS8: valid files with two or more functions get false errors, because a list of nodes is stored as a range of positions that also takes in the nodes nested between them. (blocks Phase 7: Claude can validate Klar code snippets; found 2026-12-23 building MK-PCZE)
  Verified by: the steps to reproduce in the bug entry — answer key: its **Expected** line, and the installed `klar check`
- [ ] MK-HR4A Comment at the start of a file — Bug MK-68K9: a valid file that opens with a `//` comment gets false errors. (blocks Phase 7: Claude can validate Klar code snippets; found 2026-12-23 building MK-PCZE)
  Verified by: the steps to reproduce in the bug entry — answer key: its **Expected** line, and the installed `klar check`
- [ ] MK-JR8H Checker built-ins — Bug MK-492H: the type `String` and the function `println` are reported as undefined. (blocks Phase 7: Claude can validate Klar code snippets; found 2026-12-23 trying MK-9M2J)
  Verified by: the steps to reproduce in the bug entry — answer key: its **Expected** lines, and the installed `klar check`

## Phase 1: Project Setup ✅

- [x] MK-2C89 Initialize Zig project with `build.zig` and `build.zig.zon`
- [x] MK-ASSD Create directory structure (`src/mcp/`, `src/compiler/`, `src/analysis/`, `src/utils/`, `test/`)
- [x] MK-6YAT Set up test infrastructure with `zig build test`
- [x] MK-Z86H Create `.gitstat.json` with test and build configuration
- [x] MK-2J36 Create wrapper scripts (`build.sh`, `run-tests.sh`)

## Phase 2: Core Utilities ✅

- [x] MK-2ZV7 Implement `src/utils/position.zig` (Position, Span structs)
- [x] MK-2B4J Implement `src/utils/diagnostic.zig` (Diagnostic, Severity, Hint types)
- [x] MK-YJZW Implement `src/utils/json.zig` (JSON serialization/deserialization)
- [x] MK-DVBX Write unit tests for utilities

## Phase 3: MCP Protocol Layer ✅

- [x] MK-GJW4 Implement `src/mcp/protocol.zig` (JSON-RPC 2.0 request/response types)
- [x] MK-SFUN Implement `src/mcp/transport.zig` (stdio read/write handling)
- [x] MK-QHFY Implement `src/mcp/router.zig` (tool dispatch and parameter validation)
- [x] MK-G7P2 Implement `src/mcp/server.zig` (main loop, lifecycle, initialization)
- [x] MK-NPFQ Write MCP protocol integration tests

## Phase 4: Compiler Frontend - Lexer ✅

- [x] MK-XWTC Define `src/compiler/token.zig` (token types for Klar language)
- [x] MK-QSXQ Implement `src/compiler/lexer.zig` (tokenization with position tracking)
- [x] MK-9QDX Handle string literals, numbers, identifiers, keywords, operators
- [x] MK-M95U Write comprehensive lexer tests

## Phase 5: Compiler Frontend - Parser ✅

- [x] MK-8YQE Define `src/compiler/ast.zig` (AST node types)
- [x] MK-4JZW Implement `src/compiler/parser.zig` - expression parsing
- [x] MK-HWMQ Implement statement parsing (let, return, if, while, for)
- [x] MK-7B32 Implement declaration parsing (fn, struct, enum, trait, type alias)
- [x] MK-88HU Implement module/import parsing
- [x] MK-MSVU Write parser tests with fixture files

## Phase 6: Compiler Frontend - Type Checker ✅

- [x] MK-UMBV Define `src/compiler/types.zig` (type representation)
- [x] MK-M574 Implement `src/compiler/checker.zig` - basic type checking
- [x] MK-3MN7 Implement type inference for variables
- [x] MK-W9DA Implement function signature checking
- [x] MK-TPBX Implement struct/enum type checking
- [x] MK-TREW Implement generic type handling
- [x] MK-CEU4 Collect diagnostics during type checking
- [x] MK-PSAH Write type checker tests

## Phase 7: klar_check Tool (MVP) ✅

- [x] MK-TUAP Implement `src/mcp/tools/check.zig`
- [x] MK-N2EK Parse file and run type checker
- [x] MK-X4CD Format diagnostics as JSON response
- [x] MK-PN3Y Handle `content` parameter for unsaved buffers
- [x] MK-YTJK Write integration tests for klar_check
- [ ] MK-9M2J Test end-to-end with Claude Code
  Needs: MK-DEQH, MK-NPSA, MK-Q6RH, MK-HR4A and MK-JR8H.
- [ ] MK-RDRG Source line preview — Bug MK-6NQK: `getLinePreview` in `src/mcp/tools/definition.zig` and `src/mcp/tools/references.zig` cuts a line at byte 100, which can split a character and make the reply invalid JSON. (found: qa-review 2026-12-23)
  Verified by: the steps to reproduce in the bug entry — answer key: its **Expected** line

**Milestone: MVP - Claude can validate Klar code snippets**

## Phase 8: Symbol Table & Analysis ✅

- [x] MK-5NTW Implement `src/analysis/symbols.zig` (Symbol, TypeInfo structs)
- [x] MK-NQGF Build symbol table during type checking
- [x] MK-RKWB Map positions to symbols
- [x] MK-EUF6 Track definition locations
- [x] MK-N2NH Support nested scopes
- [x] MK-GMY6 Write symbol table tests

## Phase 9: klar_hover Tool ✅

- [x] MK-758K Implement `src/mcp/tools/hover.zig`
- [x] MK-356R Look up symbol at position
- [x] MK-DJYK Return type, kind, documentation, definition location
- [x] MK-HC2S Handle edge cases (invalid position, no symbol)
- [x] MK-CPFV Write hover tool tests

## Phase 10: klar_goto_definition Tool ✅

- [x] MK-WFK2 Implement `src/mcp/tools/definition.zig`
- [x] MK-TMPY Find symbol at position
- [x] MK-VD3B Return definition file, line, column, kind, preview
- [x] MK-87H7 Handle multi-definition cases (e.g., trait methods)
- [x] MK-7JP9 Write go-to-definition tests

**Milestone: Phase 2 Complete - Claude can explore existing Klar code**

## Phase 11: Reference Index ✅

- [x] MK-WJZ4 Implement `src/analysis/references.zig`
- [x] MK-NCMM Track all usages during analysis
- [x] MK-TXS2 Index by symbol ID
- [x] MK-6RQS Support incremental updates
- [x] MK-FU7U Write reference index tests

## Phase 12: klar_references Tool ✅

- [x] MK-DG4J Implement `src/mcp/tools/references.zig`
- [x] MK-M5KP Find all usages of symbol at position
- [x] MK-43H5 Return file, line, column, context for each reference
- [x] MK-NAW2 Support `include_definition` parameter
- [x] MK-SQSS Write references tool tests

## Phase 13: klar_symbols Tool ✅

- [x] MK-AZ4F Implement `src/mcp/tools/symbols.zig`
- [x] MK-3XDM List all symbols in a file
- [x] MK-CJK6 Support `kind` filter parameter
- [x] MK-J749 Include nested children (fields, variants)
- [x] MK-95NV Return visibility and type info
- [x] MK-QKK8 Write symbols tool tests

**Milestone: Phase 3 Complete - Claude can understand code structure**

## Phase 14: Completion Engine ✅

- [x] MK-ZQNV Implement `src/analysis/completion.zig`
- [x] MK-XHP9 Analyze completion context (after `.`, in type position, etc.)
- [x] MK-BFZA Filter completions by accessibility
- [x] MK-CA7K Sort by relevance/likelihood
- [x] MK-S4F6 Support method completions on receiver types
- [x] MK-2PRR Support field completions for structs
- [x] MK-9K4E Support keyword completions
- [x] MK-ZZZ5 Write completion engine tests

## Phase 15: klar_completions Tool ✅

- [x] MK-BMSQ Implement `src/mcp/tools/completions.zig`
- [x] MK-K2RD Generate suggestions at position
- [x] MK-PY2Q Include type info, documentation, insert_text
- [x] MK-CZQY Return context info (receiver_type, trigger)
- [x] MK-T6QD Write completions tool tests

**Milestone: Phase 4 Complete - Claude can suggest valid code**

## Phase 16: Document Cache ✅

- [x] MK-87JB Implement document cache in server (`src/analysis/cache.zig`)
- [x] MK-N4NU Store file contents and parsed ASTs (CacheEntry with content hash)
- [x] MK-2T2G Invalidate on file changes (hash-based invalidation)
- [x] MK-DZFE Cache analysis results (AST and Checker stored per entry)
- [x] MK-NSUC Measure and optimize performance (CacheStats with hit rate tracking)

**Implementation notes:**
- `DocumentCache` stores parsed ASTs and type-checked results keyed by content hash
- LRU eviction when cache reaches capacity (configurable max_entries)
- `cached_analysis.zig` helper module for tools to use cached analysis
- `klar_check` tool refactored to use the helper module
- Statistics tracking: hits, misses, evictions, hit rate

**Milestone: Performance Optimization - Redundant parsing/analysis eliminated**

## Phase 17: MCP Resources ✅

- [x] MK-F4EW Implement `klar://std/docs` resource for standard library docs
- [x] MK-6EHG Implement `klar://project/structure` resource for project tree
- [x] MK-QNW8 Register resources in MCP initialization
- [x] MK-S332 Write resource tests

**Implementation notes:**
- Added `ResourceHandler` type and `registerResource()` method to Router
- Added `resources/list` and `resources/read` dispatch handlers
- `klar://std/docs` returns comprehensive Markdown documentation for Klar language
- `klar://project/structure` scans current directory for `.kl` files and builds a tree
- Resources capability advertised during MCP initialization

## Phase 18: Configuration & Polish ✅

- [x] MK-RH4G Implement `klar.json` project configuration parsing
- [x] MK-2N9W Support `KLAR_STD_PATH` environment variable
- [x] MK-MA86 Implement graceful error handling (never crash)
- [x] MK-CXD2 Add comprehensive error messages
- [x] MK-8PGP Write end-to-end integration tests
- [x] MK-5F2U Document installation in README

**Implementation notes:**
- Created `src/config.zig` with `RuntimeConfig` struct for runtime configuration
- Environment variable support: `KLAR_STD_PATH` and `KLAR_VERBOSE`
- `klar.json` parsing with std_path, project_root, source_dirs, verbose options
- Configuration precedence: env vars > klar.json > defaults
- Server main loop catches errors and continues serving (never crashes)
- Improved error messages include tool/resource names and error context
- Integration tests in `test/integration_test.zig` covering MCP lifecycle, error handling, config

## Phase 19: Standard Library ✅

- [x] MK-DCB7 Create `std/` directory structure
- [x] MK-D7J9 Implement core types (String, List, Option, Result)
- [x] MK-XTXP Implement basic I/O primitives
- [x] MK-E37X Write standard library documentation
- [x] MK-Y54W Test standard library type resolution

**Implementation notes:**
- Created `std/` directory with modular structure
- Core types implemented: `Option<T>`, `Result<T, E>`, `String`, `List<T>`, `Map<K, V>`, `Set<T>`
- Traits defined: `Display`, `Debug`, `Clone`, `Eq`, `Ord`, `Hash`, `Default`, `Iterator`
- I/O primitives: `Reader`, `Writer`, `BufReader`, `BufWriter`, `File`, `stdin/stdout/stderr`
- Documentation in `std/README.md` with usage examples
- Integration tests added for parsing generic types, traits, and type checking

## Future Work (Not in Scope for Phase 1)

Tracked for reference:
- Incremental parsing
- Background indexing
- Analysis caching between sessions
- Workspace/multi-root project support
- `klar_format` tool
- `klar_rename` tool
- `klar_fix` auto-fix tool
- `klar_explain` detailed error explanations
- Self-hosting in Klar
