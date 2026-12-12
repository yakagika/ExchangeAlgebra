#!/usr/bin/env bash
set -euo pipefail

compat_root=$(cd "$(dirname "$0")/../.." && pwd)
compat_tmp=$(mktemp -d "${TMPDIR:-/tmp}/ea-compat-p2.XXXXXX")
trap 'rm -rf "$compat_tmp"' EXIT
read -r -a compat_stack_args <<< "${STACK_ARGS:-}"

cd "$compat_tmp"
clients=(OldPath NewPath MixedPath)
if [[ ${EA_CORE_ONLY:-0} != 1 ]]; then
    clients+=(NetworkPath)
fi
for compat_client in "${clients[@]}"; do
    packages=(-package base -package exchangealgebra)
    if [[ $compat_client == NetworkPath ]]; then
        packages+=(-package exchangealgebra-simulation)
    fi
    stack ${compat_stack_args[@]+"${compat_stack_args[@]}"} \
        --stack-yaml "$compat_root/stack.yaml" exec -- ghc \
        -fno-code -fforce-recomp -v0 -fdiagnostics-color=never -i \
        -i"$compat_root/test/compat-clients" -hide-all-packages \
        "${packages[@]}" \
        -outputdir "$compat_tmp" \
        "$compat_root/test/compat-clients/$compat_client.hs"
done
printf '[PASS] umbrella, defining-module, and mixed clients compiled\n'
stack ${compat_stack_args[@]+"${compat_stack_args[@]}"} \
    --stack-yaml "$compat_root/stack.yaml" exec -- ghc \
    -fforce-recomp -v0 -fdiagnostics-color=never -i \
    -i"$compat_root/test/compat-clients" \
    -hide-all-packages -package base -package hashable -package exchangealgebra \
    -outputdir "$compat_tmp" -o "$compat_tmp/instance-client" \
    "$compat_root/test/compat-clients/InstanceMain.hs"
"$compat_tmp/instance-client"
