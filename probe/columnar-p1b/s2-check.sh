#!/usr/bin/env bash
set -euo pipefail
base=${1:?Usage: s2-check.sh BASELINE CANDIDATE NEW-OUTPUT-DIR}
candidate=${2:?missing candidate executable}
output=${3:?missing output directory}
mkdir "$output"
for input in synthetic 100 1000; do
    mkdir "$output/$input"
    "$base" --index-record "$output/$input" "$input" +RTS -N1 -T
    "$candidate" --index-compare "$output/$input" "$input" +RTS -N1 -T
    printf '[PASS] reverse index observations %s\n' "$input"
done
