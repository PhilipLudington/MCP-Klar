#!/bin/bash
# Run all tests for mcp-klar and write results to .test-results.json

set -e

cd "$(dirname "$0")"

echo "Running tests..."

# Capture test output
TEST_OUTPUT=$(zig build test 2>&1) || {
    # Tests failed
    echo "$TEST_OUTPUT"

    # Count from the "X/Y tests passed" summary, so crashed tests count as failed.
    # One line only: a second line in an arithmetic expansion is a syntax error, which
    # makes bash skip the rest of this block, "exit 1" included.
    SUMMARY=$(echo "$TEST_OUTPUT" | grep -oE '[0-9]+/[0-9]+ tests passed' | head -n 1 || true)
    COUNTS=${SUMMARY%% *}
    PASSED=${COUNTS%%/*}
    TOTAL=${COUNTS##*/}
    PASSED=${PASSED:-0}
    TOTAL=${TOTAL:-0}
    FAILED=$((TOTAL - PASSED))
    if [ "$FAILED" -lt 1 ]; then
        # The build itself failed, so no test is counted as failing.
        FAILED=1
        TOTAL=$((PASSED + FAILED))
    fi

    cat > .test-results.json << EOF
{
  "passed": $PASSED,
  "failed": $FAILED,
  "total": $TOTAL,
  "failures": ["See test output for details"]
}
EOF
    echo "Tests failed."
    exit 1
}

echo "$TEST_OUTPUT"

# Parse passed test count from Zig output
# Zig test output shows "X/Y tests passed" or just succeeds silently
PASSED=$(echo "$TEST_OUTPUT" | grep -oE '[0-9]+/[0-9]+ tests passed' | grep -oE '^[0-9]+' || echo "")

if [ -z "$PASSED" ]; then
    # No test count in output - count test declarations in source
    TOTAL=$(grep -r "^test " src/ test/ | wc -l | tr -d ' ')
    PASSED=$TOTAL
else
    TOTAL=$(echo "$TEST_OUTPUT" | grep -oE '[0-9]+/[0-9]+ tests passed' | grep -oE '/[0-9]+' | tr -d '/')
fi

cat > .test-results.json << EOF
{
  "passed": $PASSED,
  "failed": 0,
  "total": $TOTAL,
  "failures": []
}
EOF

echo "All tests passed. ($PASSED/$TOTAL)"
