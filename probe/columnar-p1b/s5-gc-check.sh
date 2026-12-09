#!/usr/bin/env bash
set -euo pipefail
candidate=${1:?Usage: bash s5-gc-check.sh CANDIDATE NEW-OUTPUT-DIR [REFERENCE]}
output=${2:?missing output directory}
reference=${3:-$candidate}
unset GHCRTS
mkdir "$output"
for input in synthetic 100 1000; do
    default="$output/$input-default"
    small="$output/$input-256k"
    mkdir "$default" "$small"
    "$reference" --index-record "$default" "$input" +RTS -N1 -T
    for size in 256k 1m 4m 64m; do
        "$candidate" --index-compare "$default" "$input" +RTS -N1 -T "-A$size"
        printf '[PASS] %s default -> %s\n' "$input" "$size"
    done
    "$reference" --index-record "$small" "$input" +RTS -N1 -T -A256k
    "$candidate" --index-compare "$small" "$input" +RTS -N1 -T -A4m
    printf '[PASS] %s 256k -> 4m\n' "$input"
done
