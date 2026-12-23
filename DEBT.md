# Project Debt

## [x] Debt MK-9M4Z: The server never frees a reply after sending it

**Status:** Paid
**Kind:** performance
**Where:** `src/mcp/server.zig` (`handleMessage`, `sendResponse`)
**Due when:** touching `src/mcp/server.zig`

**Description:** Tools and the router build each reply with the server's long-lived allocator, and nothing frees it once it is sent. Memory grows with every request for as long as a Claude Code session lasts. A debug build reports the leaks at exit. It was not paid with MK-PCZE because that item fixes memory released too early, and this is memory never released.

**Payment:** Give each request its own arena in `handleMessage`, pass it to the router and the tools, and free it after `sendResponse`.

**Verified by:** the debug build's leak report after an `initialize` and one `tools/call` — answer key: Zig's `DebugAllocator`, which must print no `leaked` line (`rules/plan-format.md` § Verified by)

**Found by:** /plan-review of MK-PCZE, 2026-12-23 — Plan Reviewer.

**Paid:** `handleMessage` gives each request its own arena, passes it to `Router.dispatch` and through it to the tools and resources, and frees it once the reply is sent; `sendResponse` frees the error object it builds (`src/mcp/server.zig`, `src/mcp/router.zig`). On fix/mk-ta62-message-validation, 2026-12-23.

---

## [ ] Debt MK-CMWR: The test wrapper cannot run a single test

**Status:** Open
**Kind:** tooling
**Where:** `run-tests.sh`, `build.zig`
**Due when:** touching `run-tests.sh` · touching `build.zig`

**Description:** `run-tests.sh` always runs the whole suite, so a builder cannot break one line and run only the test that should catch it. It was not paid with MK-DEQH because that item changes only the checker. The suite takes seconds today, so the cost is still small.

**Payment:** Add a single-test filter to the test wrapper: a `-Dtest-filter` option in `build.zig`, given to every test binary, and an argument to `run-tests.sh` that passes it on. A filtered run must not write `.test-results.json`, because AirTower's badge means the whole suite.

**Verified by:** `./run-tests.sh "Scope parent lookup"` — answer key: Zig's own summary, which must count one test passed, and an unchanged `.test-results.json` (`rules/plan-format.md` § Verified by)

**Found by:** /continue-plan on fix/mk-deqh-checker-scope-storage, 2026-12-23 — Builder.

---

## [ ] Debt MK-3MQS: The type checker's file is close to the size ceiling

**Status:** Open
**Kind:** extraction
**Where:** `src/compiler/checker.zig`
**Due when:** touching `src/compiler/checker.zig`

**Description:** `checker.zig` holds 1447 lines of code and 1926 lines in all, 74 below the 2000-line ceiling. It was not split with MK-DEQH because a split always gets its own branch.

**Payment:** Move type resolution, `resolveTypeNode` through `resolveTupleType` (about 115 lines), to `src/compiler/type_resolver.zig`. No behavior changes.

**Verified by:** `./run-tests.sh`, with no test changed — answer key: the existing checker tests, which must all pass as they stand (`rules/plan-format.md` § Verified by)

**Found by:** /qa-review on fix/mk-deqh-checker-scope-storage, 2026-12-23 — file-size-checker; reviewer's reading, not re-verified.
