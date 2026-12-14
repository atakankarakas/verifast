#!/usr/bin/env bash
# rfmt: wip/fix-match-types-loop 0c07c911 (master 0a83dba4 + match_types fix + test). Runs the new test with the fix
# and with stock 26.10 (expected: hang), then the Rust test suite. Waits for rx836dbg.sh to finish first.
set -uo pipefail
G=/content/rfmt
mkdir -p "$G"
exec > >(tee -a "$G/run.log") 2>&1
step() { echo; echo "=== $(date +%T) $*"; }
export PATH="$HOME/.cargo/bin:$PATH"
W=/content/w840; TC=nightly-2026-09-25
while [ -f /content/rx836dbg.out ] && ! grep -a -q -E '^=== [0-9:]+ done$' /content/rx836dbg.out; do sleep 30; done
STOCK="$W/verifast-26.10"; [ -x "$STOCK/bin/verifast" ] || STOCK="$HOME/.verifast/toolchains/verifast-26.10"
VFDEPS="$W/vfdeps-adf88dc"
SYSROOT="$(rustup run "$TC" rustc --print sysroot)"
build_combo() { # branch expected_head T U
  local br=$1 exp=$2 T=$3 U=$4
  step "fetch and build $br"
  rm -rf "$T"; git clone -q --depth 1 -b "$br" https://github.com/atakankarakas/verifast.git "$T"
  local h; h="$(git -C "$T" rev-parse --short=8 HEAD)"; echo "head $h"; [ "$h" = "$exp" ] || { echo "UNEXPECTED HEAD"; return 1; }
  (
    export PATH="$W/vf_decoder/bin:$VFDEPS/bin:$HOME/.cargo/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib" LIBRARY_PATH="$VFDEPS/lib" \
           OCAMLLIB="$VFDEPS/lib/ocaml" OCAMLFIND_CONF="$VFDEPS/etc/findlib.conf" \
           CAPNP_INCLUDE="$VFDEPS/include" CAPNP_INC_DIR="$VFDEPS/include" CAPNP="$VFDEPS/bin/capnp" RUSTUP_TOOLCHAIN="$TC"
    ( cd "$T/src/rust_frontend/vf_mir_exporter" && cargo +$TC build --release ) > "$G/fc-$h.log" 2>&1 || { tail -30 "$G/fc-$h.log"; exit 1; }
    ( cd "$T/src" && dune build -j "$(nproc)" vfconsole/vfconsole.exe refinement_checker/main.exe ) > "$G/fb-$h.log" 2>&1 || { grep -v '^ *$' "$G/fb-$h.log" | head -60; exit 1; }
  ) || { echo "BUILD FAILED"; return 1; }
  rm -rf "$U"; mkdir -p "$U"; cp -a "$STOCK/bin" "$U/"; chmod -R u+w "$U/bin"
  cp -a "$T/bin/rust/." "$U/bin/rust/"
  cp -f "$T/src/_build/default/vfconsole/vfconsole.exe" "$U/bin/verifast"
  cp -f "$T/src/_build/default/refinement_checker/main.exe" "$U/bin/refinement-checker"
  cp -f "$T/src/rust_frontend/vf_mir_exporter/target/release/vf_mir_exporter" "$U/bin/vf-rust-mir-exporter"
  echo "combo build OK"
}
suite() { # tag dir U
  local tag=$1 dir=$2 U=$3
  step "$tag: suite in $dir"
  ( cd "$dir" && PATH="$U/bin:$VFDEPS/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 75m "$U/bin/mysh" -cpus "$(nproc)" < testsuite.mysh ) > "$G/suite-$tag.log" 2>&1
  echo "exit $?; PASS $(grep -c '^PASS' "$G/suite-$tag.log"); $(tail -n 1 "$G/suite-$tag.log")"
  grep -a -E '^FAIL' "$G/suite-$tag.log" | cut -c1-200
}

U=/content/vfUfmt; T=/content/fmtT
if build_combo wip/fix-match-types-loop 0c07c911 "$T" "$U"; then
  step "new test with the fix and with stock 26.10"
  cd "$T/tests/rust/safe_abstraction"
  echo "## fix:   $(PATH="$U/bin:$VFDEPS/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 120 verifast trait_impl_repeated_type_param.rs 2>&1 | tail -n 1) (exit ${PIPESTATUS[0]})"
  PATH="$STOCK/bin:$VFDEPS/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 60 verifast trait_impl_repeated_type_param.rs > "$G/stock.log" 2>&1
  echo "## stock: exit $? (124 = timeout); $(tail -n 1 "$G/stock.log")"
  suite fmt-rust "$T/tests/rust" "$U"
fi
step "done"
