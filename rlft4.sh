#!/usr/bin/env bash
# rlft4: #837 xk 7b7d7438 = xj + #837's whole-array points_to for address-taken Rust local arrays (lost in the merge).
# verify; negatives if it passes.
set -uo pipefail
G=/content/rlft4
mkdir -p "$G"
exec > >(tee -a "$G/run.log") 2>&1
step() { echo; echo "=== $(date +%T) $*"; }
export PATH="$HOME/.cargo/bin:$PATH"
W=/content/w840; TC=nightly-2026-09-25; VFDEPS="$W/vfdeps-adf88dc"
STOCK="$W/verifast-26.10"; [ -x "$STOCK/bin/verifast" ] || STOCK="$HOME/.verifast/toolchains/verifast-26.10"
env_build() {
  export PATH="$W/vf_decoder/bin:$VFDEPS/bin:$HOME/.cargo/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib" LIBRARY_PATH="$VFDEPS/lib" \
         OCAMLLIB="$VFDEPS/lib/ocaml" OCAMLFIND_CONF="$VFDEPS/etc/findlib.conf" \
         CAPNP_INCLUDE="$VFDEPS/include" CAPNP_INC_DIR="$VFDEPS/include" CAPNP="$VFDEPS/bin/capnp" RUSTUP_TOOLCHAIN="$TC"
}
rebuild() { # tag sha T U
  local tag=$1 sha=$2 T=$3 U=$4
  step "$tag: rebuild at $sha in $T"
  git -C "$T" fetch -q --depth 1 https://github.com/atakankarakas/verifast.git "$sha" && git -C "$T" checkout -q FETCH_HEAD || { echo "FETCH FAILED"; return 1; }
  git -C "$T" log --oneline -1 | cut -c1-100
  ( env_build; cd "$T/src" && dune build -j "$(nproc)" vfconsole/vfconsole.exe refinement_checker/main.exe ) > "$G/fb-$tag.log" 2>&1 || { grep -a -B2 -A10 'Error' "$G/fb-$tag.log" | head -40; echo "BUILD FAILED"; return 1; }
  cp -a "$T/bin/rust/." "$U/bin/rust/"
  cp -f "$T/src/_build/default/vfconsole/vfconsole.exe" "$U/bin/verifast"
  cp -f "$T/src/_build/default/refinement_checker/main.exe" "$U/bin/refinement-checker"
  echo "build OK"
}
verify() { # tag D U [dbgfile]
  local tag=$1 D=$2 U=$3 dbg=${4:-}
  step "$tag verify.sh (15 min limit)"
  ( cd "$D" && VF_DBG_INFERRED="$dbg" VF_OUT_DIR="$U" VF_BUILD_WORK="$W" timeout 15m bash ./verify.sh ) > "$G/verify-$tag.log" 2>&1
  local rc=$?; echo "verify exit $rc"; echo $rc > "$G/rc-$tag"
  grep -a -E 'statements verified|errors found|PASSED|FAILED|rror|failwith|not yet supported|Completeness|refinement' "$G/verify-$tag.log" | cut -c1-400 | tail -12
}
neg() { # tag D U
  local tag=$1 D=$2 U=$3
  [ "$(cat "$G/rc-$tag" 2>/dev/null)" = 0 ] || { step "$tag negative suite skipped (verify failed)"; return; }
  step "$tag negative suite"
  ( cd "$D-negative" && VF_OUT_DIR="$U" VF_BUILD_WORK="$W" timeout 60m bash ./verify.sh ) > "$G/neg-$tag.log" 2>&1
  echo "negative exit $?; rejected $(grep -a -c 'REJECTED' "$G/neg-$tag.log")"
  grep -a -E 'FAILED|UNEXPECTED|PASSED' "$G/neg-$tag.log" | cut -c1-200 | tail -6
}
SYSROOT="$(rustup run "$TC" rustc --print sysroot)"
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
rebuild 837 7b7d7438313f474e5ece8f7be9ccdb14f68c2684 /content/comboXG837 /content/vfUXG837 && verify 837 "$D837" /content/vfUXG837
neg 837 "$D837" /content/vfUXG837
step "done"
