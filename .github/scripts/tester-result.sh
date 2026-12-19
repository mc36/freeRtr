#!/bin/sh
# Turn the freeRtr self-test summary into an exit code.
# The tester prints "..., on N cases, M failed, ..." and always exits 0.
log="$1"
line=$(grep -E 'summary: .* on [0-9]+ cases, [0-9]+ failed' "$log" | tail -n 1)
if [ -z "$line" ]; then
  echo "No tester summary line found in $log"
  tail -n 200 "$log"
  exit 1
fi
cases=$(echo "$line" | sed -E 's/.* on ([0-9]+) cases, .*/\1/')
failed=$(echo "$line" | sed -E 's/.* cases, ([0-9]+) failed.*/\1/')
echo "$line"
if [ -n "$GITHUB_STEP_SUMMARY" ]; then
  echo "Self-tests: $cases cases, $failed failed" >> "$GITHUB_STEP_SUMMARY"
fi
if [ "$cases" -lt 1 ]; then
  echo "No test cases ran"
  exit 1
fi
if [ "$failed" -gt 0 ]; then
  tail -n 200 "$log"
  exit 1
fi
exit 0
