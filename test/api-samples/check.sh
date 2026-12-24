#!/usr/bin/env bash
set -euo pipefail

sample_root=$(cd "$(dirname "$0")/../.." && pwd)
sample_tmp=$(mktemp -d "${TMPDIR:-/tmp}/ea-api-samples.XXXXXX")
trap 'rm -rf "$sample_tmp"' EXIT
read -r -a sample_stack_args <<< "${STACK_ARGS:-}"

cd "$sample_tmp"
for sample in Bookkeeping MultiPeriod Readout Admission Network CustomBase CustomAccount CustomValue ExactReadout Conversion Adjustment JournalSubmission NamedAdjustment GradeTwoClosing AuditCatalog Consolidation InvoiceJournal AccountNames ClosingTarget ConsolidationVocabulary JcciBookkeeping JcciMixedBookkeeping JcciQualifiedBookkeeping JcciGrade1Bookkeeping UsGaapBookkeeping; do
    packages=(-package base -package exchangealgebra)
    if [[ $sample == Network ]]; then
        packages+=(-package exchangealgebra-simulation -package array)
    fi
    stack ${sample_stack_args[@]+"${sample_stack_args[@]}"} \
        --stack-yaml "$sample_root/stack.yaml" exec -- ghc \
        -fforce-recomp -v0 -fdiagnostics-color=never -i \
        -hide-all-packages "${packages[@]}" \
        -package bytestring -package containers -package text -package time \
        -package hashable \
        -outputdir "$sample_tmp" -o "$sample_tmp/$sample" \
        "$sample_root/test/api-samples/$sample.hs"
    "$sample_tmp/$sample"
    printf '[PASS] %s compiled and ran\n' "$sample"
done
