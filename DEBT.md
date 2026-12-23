# Project Debt

## [ ] Debt MK-9M4Z: The server never frees a reply after sending it

**Status:** Open
**Kind:** performance
**Where:** `src/mcp/server.zig` (`handleMessage`, `sendResponse`)
**Due when:** touching `src/mcp/server.zig`

**Description:** Tools and the router build each reply with the server's long-lived allocator, and nothing frees it once it is sent. Memory grows with every request for as long as a Claude Code session lasts. A debug build reports the leaks at exit. It was not paid with MK-PCZE because that item fixes memory released too early, and this is memory never released.

**Payment:** Give each request its own arena in `handleMessage`, pass it to the router and the tools, and free it after `sendResponse`.

**Verified by:** the debug build's leak report after an `initialize` and one `tools/call` — answer key: Zig's `DebugAllocator`, which must print no `leaked` line (`rules/plan-format.md` § Verified by)

**Found by:** /plan-review of MK-PCZE, 2026-12-23 — Plan Reviewer.
