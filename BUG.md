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
