#!/usr/bin/env bash
# Build examples/ the way a user who copied only that directory would: with
# examples/stack.yaml, which takes the library packages from the pin written
# there (a Hackage version, or a git commit of this repository while a release
# is pending).
#
# On GitHub Actions the pin is used as written. Elsewhere (tools/ci-local.py
# before a push) a git pin of this repository is redirected to the local
# clone, so that the pinned commit is built before it is on GitHub. The lock
# file is then written to a temporary path and examples/stack.yaml.lock is
# left unchanged. The build uses its own work directory, so it does not replace
# the examples built from the repository root.
set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
read -r -a stack_args <<< "${STACK_ARGS:-}"
upstream='https://github.com/yakagika/ExchangeAlgebra.git'

cd "$root/examples"
if [[ ${GITHUB_ACTIONS:-} != true ]] && grep -q "git: $upstream" stack.yaml; then
    config=$(mktemp ./stack-standalone.XXXXXX)
    trap 'rm -f "$config" "$config.lock"' EXIT
    sed "s#git: $upstream#git: $root#" stack.yaml > "$config"
    stack ${stack_args[@]+"${stack_args[@]}"} --stack-yaml "$config" --work-dir .stack-work-standalone build
else
    stack ${stack_args[@]+"${stack_args[@]}"} --work-dir .stack-work-standalone build
fi
printf '[PASS] examples built with the pin in examples/stack.yaml\n'
