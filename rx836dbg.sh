#!/usr/bin/env bash
# rx836dbg: DEBUG. #836 (a8c4e600) fails on the combo at macros.rs:565 (Iter::fold's call of f: the Args
# placeholder typeid for the erased lifetime is not 'a). Run #836's verify.sh with VF_DBG_INFERRED=1 on
#   scratch-o836-dbg          0dc18d61 = #836's own VeriFast (f76012fb + its patches) + debug prints (verifies)
#   scratch-836-ours-combo-dbg 940b9a1a = combo xf 39239cab + debug prints (fails)
# and compare how the inferred lifetimes of that call are created and resolved. No negatives.
# Waits for rxg.sh to finish first (same machine).
set -uo pipefail
G=/content/rx836dbg
mkdir -p "$G"
exec > >(tee -a "$G/run.log") 2>&1
step() { echo; echo "=== $(date +%T) $*"; }
export PATH="$HOME/.cargo/bin:$PATH"
W=/content/w840; TC=nightly-2026-09-25
while [ -f /content/rxg.out ] && ! grep -a -q -E '^=== [0-9:]+ done$' /content/rxg.out; do sleep 30; done
STOCK="$W/verifast-26.10"; [ -x "$STOCK/bin/verifast" ] || STOCK="$HOME/.verifast/toolchains/verifast-26.10"
VFDEPS="$W/vfdeps-adf88dc"
checkout() { # dir sha
  local dir=$1 sha=$2
  rm -rf "$dir"; git init -q "$dir"; git -C "$dir" remote add origin https://github.com/atakankarakas/verify-rust-std.git
  git -C "$dir" sparse-checkout set --cone verifast-proofs library
  git -C "$dir" fetch -q --depth 1 --filter=blob:none origin "$sha" && git -C "$dir" checkout -q FETCH_HEAD || { echo "CHECKOUT FAILED $sha"; return 1; }
}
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
dbg_verify() { # tag D U
  local tag=$1 D=$2 U=$3
  step "$tag verify.sh with VF_DBG_INFERRED=1 (10 min limit)"
  ( cd "$D" && VF_DBG_INFERRED=1 VF_OUT_DIR="$U" VF_BUILD_WORK="$W" timeout 10m bash ./verify.sh ) > "$G/verify-$tag.log" 2>&1
  echo "verify exit $?; VFDBG lines $(grep -a -c '^VFDBG' "$G/verify-$tag.log")"
  grep -a -E 'statements verified|errors found|error:' "$G/verify-$tag.log" | cut -c1-300 | tail -6
  grep -a -n 'VFDBG placeholder [0-9]* at .*macros.rs(56[0-9]' "$G/verify-$tag.log" | cut -c1-200 | head -40
}
R836=/content/r836; D836="$R836/verifast-proofs/core/slice/iter.rs"
step "checkout #836 a8c4e600"
checkout "$R836" a8c4e60065ed0f140e43f8f87f0c126ce8251d7f || exit 1
sha() { ( cd "$D836/verifast-patches" && cat 01-verifast-frontend-and-core.patch 02-refinement-checker.patch 03-slice-metadata-bounds.patch | sha256sum | awk '{print $1}' ); }
if build_combo scratch-o836-dbg 0dc18d61 /content/dbgO836 /content/vfDbgO836; then
  sha > /content/vfDbgO836/.patch-sha256
  dbg_verify o836 "$D836" /content/vfDbgO836
fi
if build_combo scratch-836-ours-combo-dbg 940b9a1a /content/dbgC836 /content/vfDbgC836; then
  sha > /content/vfDbgC836/.patch-sha256
  dbg_verify c836 "$D836" /content/vfDbgC836
fi
step "done"
