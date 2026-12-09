#!/usr/bin/env bash
set -euo pipefail

probe=$(cd "$(dirname "$0")" && pwd)
cd "$probe/../.."
variant=${1:?Usage: compile.sh dev|boxed|unboxed|boxed-counts|unboxed-counts|dev-owners|boxed-owners|unboxed-owners [program]}
case "$variant" in
    boxed-counts|unboxed-counts|*-owners) programs=(Model) ;;
    *) programs=(Model FixedPriceIO Adverse ExactUpdate) ;;
esac
if [[ $# -gt 1 ]]; then
    programs=("$2")
fi

# The LTS 24.65 dependency database used by the preceding direct GHC probe.
# Override the paths when building the same snapshot on a different setup.
stack_root=${STACK_ROOT:-$HOME/.stack}
ghc=${P1B_GHC:-$stack_root/programs/aarch64-osx/ghc-9.10.3/bin/ghc}
db=${P1B_PACKAGE_DB:-$stack_root/snapshots/aarch64-osx/276b2e4c292de8b23df8fed16b5857d623cd526c47acb89b3d636c041452d3df/9.10.3/pkgdb}
export DEVELOPER_DIR=${DEVELOPER_DIR:-/Library/Developer/CommandLineTools}
export SDKROOT=${SDKROOT:-$DEVELOPER_DIR/SDKs/MacOSX.sdk}
export TMPDIR="$probe/build/tmp"
mkdir -p "$TMPDIR" "$probe/bin" "$probe/build/logs" "$probe/build/$variant"

source_dir="$PWD/src"
defines=()
objects=()
case "$variant" in
    dev|dev-owners)
        if [[ $variant == dev-owners ]]; then defines=(-DEA_COUNT_OWNERS); fi
        source_dir="$probe/build/dev-source/src"
        if [[ ! -d $source_dir ]]; then
            extraction=$(mktemp -d "$probe/build/dev-source.XXXXXX")
            git archive 83150d0 src | tar -x -C "$extraction"
            mv "$extraction" "$probe/build/dev-source"
        fi
        ;;
    boxed) defines=(-DCOLUMNAR) ;;
    unboxed) defines=(-DCOLUMNAR -DEA_UNBOXED_COLUMNS) ;;
    boxed-owners) defines=(-DCOLUMNAR -DEA_COUNT_OWNERS) ;;
    unboxed-owners) defines=(-DCOLUMNAR -DEA_UNBOXED_COLUMNS -DEA_COUNT_OWNERS) ;;
    boxed-counts) defines=(-DCOLUMNAR -DEA_COUNT_MATERIALIZE -DEA_COUNT_BAR_WORK) ;;
    unboxed-counts) defines=(-DCOLUMNAR -DEA_UNBOXED_COLUMNS -DEA_COUNT_MATERIALIZE -DEA_COUNT_BAR_WORK) ;;
    *) printf '%s\n' "Unknown variant: $variant" >&2; exit 2 ;;
esac

if [[ $variant == boxed-owners || $variant == unboxed-owners ]]; then
    rts_headers=("$("$ghc" --print-libdir)"/*/rts-*/include/Rts.h)
    if [[ ${#rts_headers[@]} != 1 || ! -f ${rts_headers[0]} ]]; then
        echo "Cannot locate the RTS headers for $ghc" >&2
        exit 1
    fi
    "$DEVELOPER_DIR/usr/bin/clang++" -std=c++17 -O2 -I"${rts_headers[0]%/Rts.h}" \
        -c "$probe/OwnerHeap.cpp" -o "$probe/build/$variant/OwnerHeap-cpp.o"
    objects=("$probe/build/$variant/OwnerHeap-cpp.o" -optl-lc++)
fi

for program in "${programs[@]}"; do
    main=()
    case "$program" in
        Adverse) ;;
        Model|FixedPriceIO|ExactUpdate|WholeLookup|HashLookup) main=(-main-is "$program") ;;
        *) printf '%s\n' "Unknown program: $program" >&2; exit 2 ;;
    esac
    log="$probe/build/logs/compile-$variant-$program.log"
    printf 'Compiling %s %s with %s\n' "$variant" "$program" "$ghc"
    if ! "$ghc" --make -v0 -j4 -O1 -XHaskell2010 -threaded -rtsopts -feager-blackholing \
        -optl-Wl,-ld_classic -pgmc "$DEVELOPER_DIR/usr/bin/clang" \
        -pgml "$DEVELOPER_DIR/usr/bin/clang" -no-user-package-db -package-db "$db" \
        -i -i"$probe" -i"$source_dir" -i"$PWD/test" -outputdir "$probe/build/$variant" \
        ${objects[@]+"${objects[@]}"} ${defines[@]+"${defines[@]}"} ${main[@]+"${main[@]}"} "$probe/$program.hs" -o "$probe/bin/$variant-$program" \
        >"$log" 2>&1; then
        cat "$log" >&2
        exit 1
    fi
    dependencies="$probe/build/logs/otool-$variant-$program.log"
    otool -L "$probe/bin/$variant-$program" | tee "$dependencies"
    awk 'NR > 1 && $1 !~ "^(/usr/lib/|/System/Library/)" {print; failed = 1}
         END {exit failed}' "$dependencies"
done
