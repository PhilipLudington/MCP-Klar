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

## [x] Bug MK-6HXY: klar_check crashes the server on ordinary Klar files

**Status:** Fixed

**System:** tool reply lifetime — `analyzeDocument` (`src/mcp/tools/cached_analysis.zig`), `buildSuccessResponse` (`src/mcp/tools/check.zig`), every tool's `makeErrorResponse`, `Router.handleToolsCall`, `Router.handleResourcesRead`

**Description:** `analyzeDocument` returns its `AnalysisResult` by value, but the `ast` and `checker` pointers inside it still point at the copy in the function's own stack frame, which is gone once it returns. `Checker.tree` points there too. `klar_check` then reads parse errors and diagnostics through dead memory. Short inline snippets happen to survive; the three real files tried did not. The server process dies, so Claude Code loses all six tools, not only this one. Found 2026-12-23 while trying MK-9M2J from a live Claude Code session.

**Steps to reproduce:**
1. Build with `./run-build.sh` and start `zig-out/bin/mcp-klar`.
2. Send `initialize`, then `tools/call` for `klar_check` with `file` set to `test/fixtures/errors.kl` (also `test/fixtures/simple.kl`, or `~/Fun/Klar/examples/hello.kl`).

**Expected:** A reply listing the file's diagnostics, and the server still running for the next call (`DESIGN.md` § Graceful Degradation: "The server should never crash").

**Actual:** Segmentation fault in `execute` at `src/mcp/tools/check.zig:96`, exit by signal 6, no reply. Claude Code reports "Connection closed".

**Verified by:** the steps to reproduce above — answer key: **Expected** (`rules/plan-format.md` § Verified by)

**Fix:** `analyzeDocument` puts the `Ast` and the `Checker` on the heap, so the pointers in `AnalysisResult` and `Checker.tree` stay valid until `deinit` (`src/mcp/tools/cached_analysis.zig`).

**Test:** `test/integration_test.zig`, "klar_check reports the undefined variable in the errors fixture (Bug MK-6HXY)".

---

## [x] Bug MK-WU4S: klar_check returns garbage bytes as the diagnostic messages in `data`

**Status:** Fixed

**System:** tool reply lifetime — `analyzeDocument` (`src/mcp/tools/cached_analysis.zig`), `buildSuccessResponse` (`src/mcp/tools/check.zig`), every tool's `makeErrorResponse`, `Router.handleToolsCall`, `Router.handleResourcesRead`

**Description:** The reply's `data.diagnostics[].message` strings are slices of memory owned by the parser's `Ast` and the `Checker`. `execute` frees both before it returns, and the server turns the reply into JSON after that. The text block is copied first, so it is correct.

**Steps to reproduce:**
1. Start `zig-out/bin/mcp-klar` and send `initialize`.
2. Send `tools/call` for `klar_check` with `file` `x.kl` and `content` `fn main() -> i32 { return zz }`.

**Expected:** Each `data.diagnostics[].message` equals the message shown for it in the text block, such as `undefined identifier 'zz'`.

**Actual:** The message is a run of `0xAA` bytes, which is also not valid UTF-8, so the reply is not valid JSON.

**Verified by:** the steps to reproduce above — answer key: **Expected** (`rules/plan-format.md` § Verified by)

**Fix:** `buildSuccessResponse` copies each message into the reply (`src/mcp/tools/check.zig`). The review found the same fault in `klar_completions`: its `receiver_type` is now copied too (`src/mcp/tools/completions.zig`).

**Test:** `test/integration_test.zig`, the two "klar_check messages in data match the text" tests and "klar_completions names the receiver type of a struct" (Bug MK-WU4S).

---

## [x] Bug MK-SPTH: Every tool answers a missing file with garbage bytes

**Status:** Fixed

**System:** tool reply lifetime — `analyzeDocument` (`src/mcp/tools/cached_analysis.zig`), `buildSuccessResponse` (`src/mcp/tools/check.zig`), every tool's `makeErrorResponse`, `Router.handleToolsCall`, `Router.handleResourcesRead`

**Description:** All six tools write their error text into a buffer on the stack and put a slice of it in the reply without copying it. The buffer is gone by the time the server turns the reply into JSON. The router builds its `Tool '…' failed` and `Resource '…' failed` messages the same way. The bytes sent are whatever the stack held, so the reply is not valid JSON and leaks process memory to the client.

**Steps to reproduce:**
1. Start `zig-out/bin/mcp-klar` and send `initialize`.
2. Send `tools/call` for any of the six tools with `file` `/nope/x.kl`, `line` 1 and `column` 1.

**Expected:** The text `Failed to read file '/nope/x.kl': FileNotFound` (`DESIGN.md` § Graceful Degradation: "File not found — Return clear error message").

**Actual:** Random bytes that are not valid UTF-8, from all six tools.

**Verified by:** the steps to reproduce above — answer key: **Expected** (`rules/plan-format.md` § Verified by)

**Fix:** The six copies of `makeErrorResponse` are one function that copies its message (`src/mcp/tools/reply.zig`), and the router allocates its two failure messages (`src/mcp/router.zig`). The read error is built at its full length, so a long path is no longer dropped from it.

**Test:** `test/integration_test.zig`, "every tool names the file it could not read (Bug MK-SPTH)", "every tool names a file with a long path it could not read (Bug MK-SPTH)" and "router names the tool or resource that failed (Bug MK-SPTH)".

---

## [x] Bug MK-D8Y9: Code nested six scopes deep crashes every tool that type-checks

**Status:** Fixed

**System:** checker scope storage — `pushScope`, `popScope`, `Scope.lookup` (`src/compiler/checker.zig`)

**Description:** Each scope keeps a pointer to its parent inside a growable list. When the list grows it moves, and every parent pointer then refers to released memory. The next name lookup that walks up the scopes crashes.

**Steps to reproduce:**
1. Start `zig-out/bin/mcp-klar` and send `initialize`.
2. Send `tools/call` for `klar_hover`, `klar_symbols` or `klar_check` with a function holding a `for` and three nested `if` blocks, the innermost reading the function's parameter.

**Expected:** A normal reply, and the server still running (`DESIGN.md` § Graceful Degradation: "The server should never crash").

**Actual:** Panic `incorrect alignment` in the scope's hash map, exit by signal 6, no reply.

**Verified by:** the steps to reproduce above — answer key: **Expected** (`rules/plan-format.md` § Verified by)

**Fix:** `pushScope` allocates each scope on its own and the list holds pointers, so a parent stays where it is when the list grows (`src/compiler/checker.zig`).

**Test:** `test/integration_test.zig`, "every tool answers for code nested six scopes deep (Bug MK-D8Y9)", and `src/compiler/checker.zig`, "Type check: names resolve through forty nested blocks (Bug MK-D8Y9)".

---

## [x] Bug MK-ZXD5: Messages that arrive together are dropped after the first

**Status:** Fixed

**System:** stdio message reading — `StdioTransport.readMessage` (`src/mcp/transport.zig`)

**Description:** `readMessage` reads up to 4096 bytes, returns at the first newline, and throws away the rest of what it read. A request sent right behind another one can land in the same read and is then never answered, so the client waits until its own timeout.

**Steps to reproduce:**
1. Start `zig-out/bin/mcp-klar`.
2. Write `initialize`, `notifications/initialized` and `tools/list` to its input in one write.

**Expected:** Every request is answered, in order.

**Actual:** Only `initialize` is answered; `tools/list` never is.

**Verified by:** the steps to reproduce above — answer key: **Expected** (`rules/plan-format.md` § Verified by)

**Fix:** `readMessage` keeps the bytes after a message's newline and uses them up before it reads again (`src/mcp/transport.zig`).

**Test:** `test/integration_test.zig`, "server answers every request that arrives in one write, in order (Bug MK-ZXD5)" and "transport returns every message whole when reads split them (Bug MK-ZXD5)".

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

## [ ] Bug MK-YJS8: Valid files with two or more functions get false errors

**Status:** Open

**System:** parser node lists — `finishNodeList`, `NodeRange` (`src/compiler/parser.zig`, `src/compiler/ast.zig`) and every loop over such a range

**Description:** The parser stores a list of nodes as the range from its first node's position to its last one's. Nodes nested inside the later items sit between those positions, so a loop over the list visits them too. With two functions, `checkModule` checks the second one's statements again as if they stood at the top of the file, outside any function. The crash of Bug MK-6HXY hid this.

**Steps to reproduce:**
1. Start `zig-out/bin/mcp-klar` and send `initialize`.
2. Send `tools/call` for `klar_check` with a file holding `fn add(a: i32, b: i32) -> i32 { return a + b }` and `fn main() -> i32 { return 0 }`, one statement per line.
3. One function is enough: send `klar_check` with `fn f(a: bool)` holding `let x = 1` and then two `if a` blocks, the first with `let y = 2` and `y`, the second with `let y = 3` and `y`, one statement per line.

**Expected:** 0 errors, as the installed `klar check` reports.

**Actual:** `return type mismatch: expected void, found i32`. `~/Fun/Klar/examples/hello.kl` gets several such errors. Step 3 gives `redefinition of 'y'` (qa-review of MK-DEQH, 2026-12-23, reviewer's probe).

**Verified by:** the steps to reproduce above — answer key: **Expected** (`rules/plan-format.md` § Verified by)

---

## [ ] Bug MK-68K9: A file that opens with a comment gets false errors

**Status:** Open

**System:** parser comment skipping — `Parser.init`, `Parser.advance` (`src/compiler/parser.zig`)

**Description:** `advance` skips comments, but the parser's first token does not go through that skip, so a `//` comment on the first line is parsed as an expression.

**Steps to reproduce:**
1. Start `zig-out/bin/mcp-klar` and send `initialize`.
2. Send `tools/call` for `klar_check` with a `// hi` line followed by `fn main() -> i32 { return 0 }`.

**Expected:** 0 errors, as the installed `klar check` reports.

**Actual:** `1:1: error: expected expression`, and a false return type error after it.

**Verified by:** the steps to reproduce above — answer key: **Expected** (`rules/plan-format.md` § Verified by)

---

## [ ] Bug MK-492H: klar_check rejects the built-ins `String` and `println`

**Status:** Open

**System:** checker built-ins — the primitive type and built-in function tables in `src/compiler/checker.zig`

**Description:** The checker does not know the type `String`, so code that names it, as both files in `test/fixtures/` do, is reported as an error. The installed compiler accepts it: `klar check` on a function returning `String` with a number in its body gives only `return type mismatch: expected String, got i32`. The built-in function `println` is unknown in the same way.

**Steps to reproduce:**
1. Start `zig-out/bin/mcp-klar` and send `initialize`.
2. Send `tools/call` for `klar_check` with `file` `x.kl` and `content` `fn f() -> String { 1 }`.
3. Do the same with a `main` that calls `println("x")` and returns 0.

**Expected:** Step 2: one error, for returning a number where `String` is expected. Step 3: 0 errors.

**Actual:** Step 2: two errors, both `undefined type 'String'`. Step 3: `undefined identifier 'println'`.

**Verified by:** the steps to reproduce above — answer key: **Expected** (`rules/plan-format.md` § Verified by)

---

## [ ] Bug MK-6NQK: A long source line with accented text makes the reply invalid JSON

**Status:** Open

**Deferred:** Phase 7 — Source line preview line

**System:** source line preview — `getLinePreview` (`src/mcp/tools/definition.zig`, `src/mcp/tools/references.zig`)

**Description:** `klar_definition` and `klar_references` show the source line of what they found, cut at 100 bytes. A character that takes more than one byte can sit across that cut. Half of it is then sent, which is not valid UTF-8.

**Steps to reproduce:**
1. Start `zig-out/bin/mcp-klar` and send `initialize`.
2. Send `tools/call` for `klar_definition` with `file` `x.kl`, `line` 1, `column` 5 and `content` `let x = "…"`, where the string is 90 `a` followed by 20 `é`.

**Expected:** A preview cut between two characters, in a reply that is valid JSON.

**Actual:** The preview ends in a lone `0xC3` byte, so the reply is not valid JSON.

**Verified by:** the steps to reproduce above — answer key: **Expected** (`rules/plan-format.md` § Verified by)

**Found by:** /qa-review on fix/mk-pcze-tool-reply-lifetime, 2026-12-23 — code-reviewer; reviewer's evidence, not re-read.

---

## [x] Bug MK-BXAK: A message of the wrong shape crashes the server

**Status:** Fixed

**System:** message validation — `Server.handleMessage` (`src/mcp/server.zig`)

**Description:** `handleMessage` takes the message to be a JSON object and its `method` to be a string without checking either. Any other shape stops the server. Claude Code is not known to send one.

**Steps to reproduce:**
1. Start `zig-out/bin/mcp-klar`.
2. Send the line `[1]`, or `{"jsonrpc":"2.0","id":1,"method":1}`.

**Expected:** An error reply with code -32600 (invalid request), and the server still running (`DESIGN.md` § Graceful Degradation: "The server should never crash").

**Actual:** Panic `access of union field 'object' while field 'array' is active` (or `'string'` while `'integer'`), exit by signal 6, no reply.

**Verified by:** the steps to reproduce above — answer key: **Expected** (`rules/plan-format.md` § Verified by)

**Found by:** /qa-review fix-check on fix/mk-pcze-tool-reply-lifetime, 2026-12-23 — code-reviewer; verified by reading `src/mcp/server.zig:141`.

**Fix:** `handleMessage` checks that the message is an object and its `method` a string, and answers -32600 when either is not. It reads the `id` before those checks, so the reply carries it, for a missing method too (`src/mcp/server.zig`).

**Test:** `test/integration_test.zig`, "server refuses a message of the wrong shape and keeps running (Bug MK-BXAK)".

---

## [ ] Bug MK-9CQ7: The server never stops when its input breaks

**Status:** Open

**System:** server main loop — `Server.run` (`src/mcp/server.zig`)

**Description:** When reading its input fails, `run` logs the error and tries again, except for `EndOfStream` and `BrokenPipe`. `File.read` (`src/compat.zig`) returns neither of those: it returns `InputOutput` or `Unexpected`. An input that keeps failing therefore makes the server loop forever, using a full processor core and logging on every pass.

**Steps to reproduce:**
1. Run `zig-out/bin/mcp-klar < /tmp`, so every read of its input fails.

**Expected:** The server logs the error once and exits.

**Actual:** It keeps running, and wrote about 19 MB of the same log line to stderr in one second.

**Verified by:** the steps to reproduce above — answer key: **Expected** (`rules/plan-format.md` § Verified by)

**Found by:** /qa-review on fix/mk-npsa-stdio-message-reading, 2026-12-23 — code-reviewer; reviewer's evidence, not re-run; `src/mcp/server.zig:97` and `src/compat.zig:296` read.

---

## [x] Bug MK-7G94: A line or column number above 4,294,967,295 crashes the server

**Status:** Closed — not fixed

**System:** tool position arguments — `execute` (`src/mcp/tools/hover.zig`, `src/mcp/tools/definition.zig`, `src/mcp/tools/references.zig`, `src/mcp/tools/completions.zig`)

**Description:** The four tools that take a position convert `line` and `column` to a 32-bit number after checking only that they are above zero. A larger value stops the server.

**Steps to reproduce:**
1. Start `zig-out/bin/mcp-klar`.
2. Send `tools/call` for `klar_hover` with `file` `a.kl`, `content` `let x = 1`, `line` 4294967296 and `column` 1.

**Expected:** An error reply, and the server still running (`DESIGN.md` § Graceful Degradation: "The server should never crash").

**Actual:** Panic `integer does not fit in destination type` at `src/mcp/tools/hover.zig:72`, exit 134, no reply.

**Found by:** /qa-review on fix/mk-ta62-message-validation, 2026-12-23 — code-reviewer and security-checker; reproduced on a fresh build.

**Closed:** 2026-12-25 — not fixed, because no real request reaches it: no source file has that many lines, and Claude Code, the server's one client, has no reason to send such a number. It is a missing check in this server, not a limit of Klar. The fix, if it is ever wanted, is about 8 lines: refuse a value that does not fit, in all eight places. Decided by Philip.

**Klar's answer:** 2026-12-29 — not a limit of Klar and not a bug there: no real file reaches it, so Klar files and documents nothing. From mail: Klar, 2026-12-29, `nesting-and-line-limits-answer`.

---

## [x] Bug MK-T7BF: Very deeply nested code crashes the server

**Status:** Closed — not fixed

**System:** parser nesting depth — `parsePrecedence`, `parsePrefixExpr` (`src/compiler/parser.zig`)

**Description:** The parser calls itself once per nesting level and has no limit, so very deep nesting runs out of stack and ends the server.

**Steps to reproduce:**
1. Start `zig-out/bin/mcp-klar`.
2. Send `tools/call` for `klar_check` with `file` `a.kl` and `content` `let x = ` followed by 10,000 `(`.

**Expected:** A diagnostic, and the server still running (`DESIGN.md` § Graceful Degradation: "The server should never crash").

**Actual:** Segmentation fault in `parsePrefixExpr`, exit 134, no reply. The same request with 1,000 `(` is answered.

**Found by:** /qa-review on fix/mk-ta62-message-validation, 2026-12-23 — security-checker; reproduced on a fresh build.

**Closed:** 2026-12-25 — not fixed, because nobody writes code nested that deep, and the Klar compiler crashes on it too: `klar check` 0.5.0 passes 2,827 nested brackets and crashes at 2,897. Klar's docs name no nesting limit. Klar was asked the same day whether it is a known limitation (mail `nesting-and-line-limits`); if Klar sets a limit, this parser should use the same number. Decided by Philip.

**Klar's answer:** 2026-12-29 — a bug in Klar, not a known limitation: Klar Bug KL-WXR7, deferred until after v0.6.0. The planned fix is a maximum depth named in Klar's docs, with an error past it. The number is not chosen yet; Klar mails it here when it is. Nothing changes here until then. This is the Klar session's judgement, not a ruling by Philip. From mail: Klar, 2026-12-29, `nesting-and-line-limits-answer`.
