#!/usr/bin/env bash
set -euo pipefail

# Both binaries use this probe. Build the first against c9e5651 and the
# second against the candidate. Keep the reference files for inspection.
baseline=${1:?Usage: s1-check.sh BASELINE CANDIDATE NEW-OUTPUT-DIR}
candidate=${2:?missing candidate executable}
output=${3:?missing output directory}
mkdir "$output"
for input in synthetic 100 1000; do
    mkdir "$output/$input"
    "$baseline" --bar-record "$output/$input" "$input" +RTS -N1 -T
    "$candidate" --bar-compare "$output/$input" "$input" +RTS -N1 -T
    printf '[PASS] bar observations %s\n' "$input"
done
