#!/usr/bin/env bash
set -euo pipefail
base=${1:?Usage: s2-check.sh BASELINE CANDIDATE NEW-OUTPUT-DIR [--strict]}
candidate=${2:?missing candidate executable}
output=${3:?missing output directory}
mode=${4:-}
[[ $# -le 4 && ( -z $mode || $mode == --strict ) ]] || exit 2
mkdir "$output"
for input in synthetic 100 1000; do
    compare=--index-compare
    if [[ $input == synthetic && $mode != --strict ]] && ! cmp -s "$base" "$candidate"; then
        # The base's layout also depends on its argument length.
        scratch=$(mktemp -d /tmp/ea-order.XXXXXX)
        trap 'rm -rf "$scratch"' EXIT
        reference="$scratch/s2-default/synthetic"
        mkdir -p "$reference"
        "$base" --index-record "$reference" "$input" +RTS -N1 -T -A4m
        cp -R "$reference" "$output/$input"
        # Older probe binaries support the exact comparison. Use the group
        # comparison only when a cross-version reference actually differs.
        if "$candidate" --index-compare "$output/$input" "$input" +RTS -N1 -T >"$scratch/strict.log" 2>"$scratch/strict.err"; then
            cat "$scratch/strict.log"
            printf '[PASS] reverse index observations %s\n' "$input"
            continue
        elif ! grep -Eq '^index differs in tuple-[0-9]+-rows-(one|all)$' "$scratch/strict.err"; then
            cat "$scratch/strict.log" "$scratch/strict.err" >&2
            exit 1
        fi
        compare=--index-compare-base
    else
        mkdir "$output/$input"
        "$base" --index-record "$output/$input" "$input" +RTS -N1 -T
    fi
    "$candidate" "$compare" "$output/$input" "$input" +RTS -N1 -T
    printf '[PASS] reverse index observations %s\n' "$input"
done
