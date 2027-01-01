#!/usr/bin/env bash
# The games' Node tests, for some of the games, or all of them:
#
#     ./run-tests.sh shroomie poco      (`cartridj` is the toolkit's own)
#     ./run-tests.sh
#
# One build, then a process for each test namespace, several at a time.
# `npm run test:node` runs them all in one process, which takes longer.
set -euo pipefail
cd "$(dirname "$0")"

config='{:autorun false}'
if [ $# -gt 0 ]; then
  names=$(IFS='|'; echo "$*")
  config="{:autorun false :ns-regexp \"^($names)\\\\..*-test\$\"}"
fi
clojure -M -m shadow.cljs.devtools.cli compile test --config-merge "$config"

# the namespaces to run: those of the folders on the tests' classpath (deps.edn)
wanted=${names:-.*}
spaces=$(find ../libs/cartridj/test/cljs live/test */test/cljs -name '*_test.cljs' -exec sed -nE 's/^\(ns ([^ ]+-test).*/\1/p' {} + |
         sort -u | grep -E "^($wanted)\\.")
[ -n "$spaces" ] || { echo "no tests for: $*" >&2; exit 1; }

logs=$(mktemp -d)
trap 'rm -rf "$logs"' EXIT
status=0
xargs -P "$(nproc)" -I{} sh -c 'node target/test/test.js --test={} > "$1/{}" 2>&1 || touch "$1/{}.failed"' _ "$logs" <<< "$spaces" || status=1
for space in $spaces; do
  # (each has to say it ran something: a name that matches no tests passes)
  if [ -e "$logs/$space.failed" ] || ! grep -qE '^Ran [1-9][0-9]* tests' "$logs/$space" ||
     ! grep -q '^0 failures, 0 errors' "$logs/$space"; then
    status=1
    echo "::error::$space failed"
    cat "$logs/$space"
  else
    echo "$space: $(grep '^Ran' "$logs/$space")"
  fi
done
exit $status
