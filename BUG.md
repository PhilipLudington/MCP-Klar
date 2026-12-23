# Project Bugs
<!-- format: bug 1 -->

## [x] Bug MK-ED24: README install steps clone from a placeholder address

**Status:** Fixed

**Reviewed:** 2026-12-23 1b9cf54f (gaps 0, Philip 0)

**System:** README install steps — `README.md` § Building from Source

**Description:** The clone command in `README.md` (line 25) still has the placeholder account name `your-username`, so the first install step fails for anyone following the published README. The fix is to use `https://github.com/PhilipLudington/MCP-Klar.git`. From mail: scratchpad, 2026-12-23, `readme-clone-address`.

**Steps to reproduce:**
1. Open `README.md` § Building from Source.
2. Run its clone command, `git clone https://github.com/your-username/MCP-Klar.git`.

**Expected:** The command names `https://github.com/PhilipLudington/MCP-Klar.git` and clones the repository.

**Actual:** The command names an address that returned 404 on 2026-12-23, so the clone fails.

**Verified by:** the steps to reproduce above — answer key: **Expected** (`rules/plan-format.md` § Verified by)

**Fix:** The clone command names `https://github.com/PhilipLudington/MCP-Klar.git` (`README.md:25`).

**Test:** none — the defect is one line of README text, which no test reads; the corrected command was run by hand on 2026-12-23 and cloned the repository.

---

## [x] Bug MK-E7A5: run-tests.sh reports success when several tests fail

**Status:** Fixed

**System:** test wrapper result — `run-tests.sh`

**Description:** The failure branch collected every `N failed` count in the output. With more than one, the sum `$((PASSED + FAILED))` was a syntax error, and bash skipped the rest of the branch, `exit 1` included. Found 2026-12-23 on the failing tests for MK-PCZE.

**Steps to reproduce:**
1. Make at least one test fail and run `./run-tests.sh` when Zig prints more than one `N failed` count.

**Expected:** `Tests failed.` and exit 1.

**Actual:** `All tests passed. (262/266)`, exit 0, and `"failed": 0` in `.test-results.json`.

**Verified by:** the steps to reproduce above — answer key: **Expected** (`rules/plan-format.md` § Verified by)

**Fix:** The branch reads one `X/Y tests passed` summary and counts the difference, so crashed tests count too (`run-tests.sh`).

**Test:** none — the wrapper has no test harness; the same failing tree gave exit 0 before the fix and exit 1 with 5 failed after it.

---

## [ ] Bug MK-6HXY: klar_check crashes the server on ordinary Klar files

**Status:** Open

**System:** tool reply lifetime — `analyzeDocument` (`src/mcp/tools/cached_analysis.zig`), `buildSuccessResponse` (`src/mcp/tools/check.zig`), every tool's `makeErrorResponse`, `Router.handleToolsCall`, `Router.handleResourcesRead`

**Description:** `analyzeDocument` returns its `AnalysisResult` by value, but the `ast` and `checker` pointers inside it still point at the copy in the function's own stack frame, which is gone once it returns. `Checker.tree` points there too. `klar_check` then reads parse errors and diagnostics through dead memory. Short inline snippets happen to survive; the three real files tried did not. The server process dies, so Claude Code loses all six tools, not only this one. Found 2026-12-23 while trying MK-9M2J from a live Claude Code session.

**Steps to reproduce:**
1. Build with `./run-build.sh` and start `zig-out/bin/mcp-klar`.
2. Send `initialize`, then `tools/call` for `klar_check` with `file` set to `test/fixtures/errors.kl` (also `test/fixtures/simple.kl`, or `~/Fun/Klar/examples/hello.kl`).

**Expected:** A reply listing the file's diagnostics, and the server still running for the next call (`DESIGN.md` § Graceful Degradation: "The server should never crash").

**Actual:** Segmentation fault in `execute` at `src/mcp/tools/check.zig:96`, exit by signal 6, no reply. Claude Code reports "Connection closed".

**Verified by:** the steps to reproduce above — answer key: **Expected** (`rules/plan-format.md` § Verified by)

---

## [ ] Bug MK-WU4S: klar_check returns garbage bytes as the diagnostic messages in `data`

**Status:** Open

**System:** tool reply lifetime — `analyzeDocument` (`src/mcp/tools/cached_analysis.zig`), `buildSuccessResponse` (`src/mcp/tools/check.zig`), every tool's `makeErrorResponse`, `Router.handleToolsCall`, `Router.handleResourcesRead`

**Description:** The reply's `data.diagnostics[].message` strings are slices of memory owned by the parser's `Ast` and the `Checker`. `execute` frees both before it returns, and the server turns the reply into JSON after that. The text block is copied first, so it is correct.

**Steps to reproduce:**
1. Start `zig-out/bin/mcp-klar` and send `initialize`.
2. Send `tools/call` for `klar_check` with `file` `x.kl` and `content` `fn main() -> i32 { return zz }`.

**Expected:** Each `data.diagnostics[].message` equals the message shown for it in the text block, such as `undefined identifier 'zz'`.

**Actual:** The message is a run of `0xAA` bytes, which is also not valid UTF-8, so the reply is not valid JSON.

**Verified by:** the steps to reproduce above — answer key: **Expected** (`rules/plan-format.md` § Verified by)

---

## [ ] Bug MK-SPTH: Every tool answers a missing file with garbage bytes

**Status:** Open

**System:** tool reply lifetime — `analyzeDocument` (`src/mcp/tools/cached_analysis.zig`), `buildSuccessResponse` (`src/mcp/tools/check.zig`), every tool's `makeErrorResponse`, `Router.handleToolsCall`, `Router.handleResourcesRead`

**Description:** All six tools write their error text into a buffer on the stack and put a slice of it in the reply without copying it. The buffer is gone by the time the server turns the reply into JSON. The router builds its `Tool '…' failed` and `Resource '…' failed` messages the same way. The bytes sent are whatever the stack held, so the reply is not valid JSON and leaks process memory to the client.

**Steps to reproduce:**
1. Start `zig-out/bin/mcp-klar` and send `initialize`.
2. Send `tools/call` for any of the six tools with `file` `/nope/x.kl`, `line` 1 and `column` 1.

**Expected:** The text `Failed to read file '/nope/x.kl': FileNotFound` (`DESIGN.md` § Graceful Degradation: "File not found — Return clear error message").

**Actual:** Random bytes that are not valid UTF-8, from all six tools.

**Verified by:** the steps to reproduce above — answer key: **Expected** (`rules/plan-format.md` § Verified by)

---

## [ ] Bug MK-D8Y9: Code nested six scopes deep crashes every tool that type-checks

**Status:** Open

**System:** checker scope storage — `pushScope`, `popScope`, `Scope.lookup` (`src/compiler/checker.zig`)

**Description:** Each scope keeps a pointer to its parent inside a growable list. When the list grows it moves, and every parent pointer then refers to released memory. The next name lookup that walks up the scopes crashes.

**Steps to reproduce:**
1. Start `zig-out/bin/mcp-klar` and send `initialize`.
2. Send `tools/call` for `klar_hover`, `klar_symbols` or `klar_check` with a function holding a `for` and three nested `if` blocks, the innermost reading the function's parameter.

**Expected:** A normal reply, and the server still running (`DESIGN.md` § Graceful Degradation: "The server should never crash").

**Actual:** Panic `incorrect alignment` in the scope's hash map, exit by signal 6, no reply.

**Verified by:** the steps to reproduce above — answer key: **Expected** (`rules/plan-format.md` § Verified by)

---

## [ ] Bug MK-ZXD5: Messages that arrive together are dropped after the first

**Status:** Open

**System:** stdio message reading — `StdioTransport.readMessage` (`src/mcp/transport.zig`)

**Description:** `readMessage` reads up to 4096 bytes, returns at the first newline, and throws away the rest of what it read. A request sent right behind another one can land in the same read and is then never answered, so the client waits until its own timeout.

**Steps to reproduce:**
1. Start `zig-out/bin/mcp-klar`.
2. Write `initialize`, `notifications/initialized` and `tools/list` to its input in one write.

**Expected:** Every request is answered, in order.

**Actual:** Only `initialize` is answered; `tools/list` never is.

**Verified by:** the steps to reproduce above — answer key: **Expected** (`rules/plan-format.md` § Verified by)

---

## [ ] Bug MK-KERB: The server answers a notification with an error

**Status:** Open

**Deferred:** Phase 7 — MK-9M2J, the Claude Code end-to-end test; Claude Code still connects and calls tools despite it.

**System:** notification handling — `Router.dispatch` (`src/mcp/router.zig`), `Server.handleMessage` (`src/mcp/server.zig`)

**Description:** MCP clients send `notifications/initialized`, but the router only knows the name `initialized`. The message has no `id`, so it is a JSON-RPC notification and must get no reply.

**Steps to reproduce:**
1. Start `zig-out/bin/mcp-klar` and send `initialize`.
2. Send `{"jsonrpc":"2.0","method":"notifications/initialized"}`.

**Expected:** No reply.

**Actual:** `{"jsonrpc":"2.0","id":null,"error":{"code":-32601,"message":"Unknown method"}}`

**Verified by:** the steps to reproduce above — answer key: **Expected** (`rules/plan-format.md` § Verified by)

---

## [ ] Bug MK-492H: klar_check rejects the built-in type `String`

**Status:** Open

**Deferred:** Phase 7 — MK-9M2J, the Claude Code end-to-end test; whether that test needs it fixed is a scope question for Philip.

**System:** checker built-ins — the primitive type and built-in function tables in `src/compiler/checker.zig`

**Description:** The checker does not know the type `String`, so code that names it, as both files in `test/fixtures/` do, is reported as an error. The installed compiler accepts it: `klar check` on a function returning `String` with a number in its body gives only `return type mismatch: expected String, got i32`.

**Steps to reproduce:**
1. Start `zig-out/bin/mcp-klar` and send `initialize`.
2. Send `tools/call` for `klar_check` with `file` `x.kl` and `content` `fn f() -> String { 1 }`.

**Expected:** One error, for returning a number where `String` is expected.

**Actual:** Two errors, both `undefined type 'String'`.

**Verified by:** the steps to reproduce above — answer key: **Expected** (`rules/plan-format.md` § Verified by)
