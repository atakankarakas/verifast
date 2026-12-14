#!/usr/bin/env bash
# rlft: the #1088 erased-lifetime binding fix ("combo: bind erased reference lifetimes when #1088's projection
# lookup ignores them") on all four combos. Incremental rebuilds in the existing build dirs.
#   836 scratch-836-ours-combo-xh 6aa3a838 (= xf 39239cab + fix)   expected: macros.rs:565 gone
#   837 scratch-837-ours-combo-xh a0379996 (= xg a4afe3ca + fix)   expected: lib.rs:1084 gone (same family?)
#   842 scratch-842-combo-fix3    6dbeba42 (= fix2 2a481221 + fix) regression check (was all green)
#   840 scratch-840-combo-fix3    4aea52c4 (= b669f6e0 + fix)      regression check
# Phase 1: verify.sh 836, 837, 842, 840. Phase 2: Rust suite with the 842 build. Phase 3: negatives where verify passed.
set -uo pipefail
G=/content/rlft
mkdir -p "$G"
exec > >(tee -a "$G/run.log") 2>&1
step() { echo; echo "=== $(date +%T) $*"; }
export PATH="$HOME/.cargo/bin:$PATH"
W=/content/w840; TC=nightly-2026-09-25; VFDEPS="$W/vfdeps-adf88dc"
SYSROOT="$(rustup run "$TC" rustc --print sysroot)"
rebuild() { # tag sha T U
  local tag=$1 sha=$2 T=$3 U=$4
  step "$tag: rebuild at $sha in $T"
  [ -d "$T/.git" ] && [ -x "$U/bin/verifast" ] || { echo "MISSING $T or $U"; return 1; }
  git -C "$T" fetch -q --depth 1 https://github.com/atakankarakas/verifast.git "$sha" && git -C "$T" checkout -q FETCH_HEAD || { echo "FETCH FAILED"; return 1; }
  git -C "$T" log --oneline -1 | cut -c1-100
  (
    export PATH="$W/vf_decoder/bin:$VFDEPS/bin:$HOME/.cargo/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib" LIBRARY_PATH="$VFDEPS/lib" \
           OCAMLLIB="$VFDEPS/lib/ocaml" OCAMLFIND_CONF="$VFDEPS/etc/findlib.conf" \
           CAPNP_INCLUDE="$VFDEPS/include" CAPNP_INC_DIR="$VFDEPS/include" CAPNP="$VFDEPS/bin/capnp" RUSTUP_TOOLCHAIN="$TC"
    ( cd "$T/src" && dune build -j "$(nproc)" vfconsole/vfconsole.exe refinement_checker/main.exe ) > "$G/fb-$tag.log" 2>&1 || { grep -a -B2 -A10 'Error' "$G/fb-$tag.log" | head -40; exit 1; }
  ) || { echo "BUILD FAILED"; return 1; }
  cp -a "$T/bin/rust/." "$U/bin/rust/"
  cp -f "$T/src/_build/default/vfconsole/vfconsole.exe" "$U/bin/verifast"
  cp -f "$T/src/_build/default/refinement_checker/main.exe" "$U/bin/refinement-checker"
  echo "build OK"
}
verify() { # tag D U
  local tag=$1 D=$2 U=$3
  step "$tag verify.sh (15 min limit)"
  ( cd "$D" && VF_OUT_DIR="$U" VF_BUILD_WORK="$W" timeout 15m bash ./verify.sh ) > "$G/verify-$tag.log" 2>&1
  local rc=$?; echo "verify exit $rc"; echo $rc > "$G/rc-$tag"
  grep -a -E 'already installed|statements verified|errors found|PASSED|FAILED|rror|failwith|not yet supported|Completeness|refinement' "$G/verify-$tag.log" | cut -c1-400 | tail -14
}
neg() { # tag D U
  local tag=$1 D=$2 U=$3
  [ "$(cat "$G/rc-$tag" 2>/dev/null)" = 0 ] || { step "$tag negative suite skipped (verify failed)"; return; }
  step "$tag negative suite"
  ( cd "$D-negative" && VF_OUT_DIR="$U" VF_BUILD_WORK="$W" timeout 60m bash ./verify.sh ) > "$G/neg-$tag.log" 2>&1
  echo "negative exit $?; rejected $(grep -a -c 'REJECTED' "$G/neg-$tag.log")"
  grep -a -E 'FAILED|UNEXPECTED|PASSED' "$G/neg-$tag.log" | cut -c1-200 | tail -6
}
suite() { # tag dir U
  local tag=$1 dir=$2 U=$3
  step "$tag: suite in $dir"
  ( cd "$dir" && PATH="$U/bin:$VFDEPS/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 75m "$U/bin/mysh" -cpus "$(nproc)" < testsuite.mysh ) > "$G/suite-$tag.log" 2>&1
  echo "exit $?; PASS $(grep -c '^PASS' "$G/suite-$tag.log"); $(tail -n 1 "$G/suite-$tag.log")"
  grep -a -E '^FAIL' "$G/suite-$tag.log" | cut -c1-200
}
D836=/content/r836/verifast-proofs/core/slice/iter.rs
D837=/content/r837/verifast-proofs/core/iter/adapters
D842=/content/r842/verifast-proofs/alloc/collections/btree/node.rs
D840=/content/r840/verifast-proofs/core/slice/mod.rs
rebuild 836 6aa3a8389eead611f258b1e3b6367a943a372d9e /content/comboX836 /content/vfUX836 && verify 836 "$D836" /content/vfUX836
rebuild 837 a0379996c81e6f5fc18562f8ea0ca81bff63d40a /content/comboXG837 /content/vfUXG837 && verify 837 "$D837" /content/vfUXG837
rebuild 842 6dbeba422cdbe104baa62cd9b2e217d6095e1a92 /content/comboFix2A /content/vfUfix2A && verify 842 "$D842" /content/vfUfix2A
rebuild 840 4aea52c4b082d67fe8a352298685a59211dc025d /content/comboFixB /content/vfUfixB && verify 840 "$D840" /content/vfUfixB
[ -x /content/vfUfix2A/bin/verifast ] && suite 842-rust /content/comboFix2A/tests/rust /content/vfUfix2A
neg 836 "$D836" /content/vfUX836
neg 837 "$D837" /content/vfUXG837
neg 842 "$D842" /content/vfUfix2A
neg 840 "$D840" /content/vfUfixB
step "done"
