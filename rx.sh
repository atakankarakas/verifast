#!/usr/bin/env bash
# rx: EXPERIMENT. Would #836 (a8c4e600) and #837 (96a260d7) verify on master + our open PRs + their patches + the
# interaction fixes, if #1108's exported-safe-trait check allowed their explicit specs? Branches (fork):
#   scratch-836-ours-combo-xf 39239cab = o836 a18e22e3 + check disabled + fixes
#   scratch-837-ours-combo-xf b3e04226 = o837x 370e7ea7 (o837 + check disabled) + fixes
# Waits for rfix.sh to finish first (same machine). verify.sh gets 25 minutes (the PRs' CI jobs take ~2-4 minutes).
set -uo pipefail
G=/content/rx
mkdir -p "$G"
exec > >(tee -a "$G/run.log") 2>&1
step() { echo; echo "=== $(date +%T) $*"; }
export PATH="$HOME/.cargo/bin:$PATH"
W=/content/w840; TC=nightly-2026-09-25
while [ -f /content/rfix.out ] && ! grep -a -q -E '^=== [0-9:]+ done$' /content/rfix.out; do sleep 30; done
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
run_pr() { # tag D U
  local tag=$1 D=$2 U=$3
  step "$tag verify.sh (25 min limit)"
  ( cd "$D" && VF_OUT_DIR="$U" VF_BUILD_WORK="$W" timeout 25m bash ./verify.sh ) > "$G/verify-$tag.log" 2>&1
  local rc=$?; echo "verify exit $rc"
  grep -a -E 'already installed|statements verified|errors found|PASSED|FAILED|rror|failwith|not yet supported' "$G/verify-$tag.log" | cut -c1-400 | tail -20
  if [ $rc = 0 ]; then
    step "$tag negative suite"
    ( cd "$D-negative" && VF_OUT_DIR="$U" VF_BUILD_WORK="$W" timeout 60m bash ./verify.sh ) > "$G/neg-$tag.log" 2>&1
    echo "negative exit $?; rejected $(grep -a -c 'REJECTED' "$G/neg-$tag.log")"
    grep -a -E 'FAILED|UNEXPECTED|PASSED' "$G/neg-$tag.log" | cut -c1-200 | tail -10
  fi
}
R836=/content/r836; D836="$R836/verifast-proofs/core/slice/iter.rs"
step "checkout #836 a8c4e600"
if checkout "$R836" a8c4e60065ed0f140e43f8f87f0c126ce8251d7f && build_combo scratch-836-ours-combo-xf 39239cab /content/comboX836 /content/vfUX836; then
  ( cd "$D836/verifast-patches" && cat 01-verifast-frontend-and-core.patch 02-refinement-checker.patch 03-slice-metadata-bounds.patch \
      | sha256sum | awk '{print $1}' ) > /content/vfUX836/.patch-sha256
  run_pr 836 "$D836" /content/vfUX836
fi
R837=/content/r837; D837="$R837/verifast-proofs/core/iter/adapters"
step "checkout #837 96a260d7"
if checkout "$R837" 96a260d716b22a98e21264f7050b56037c9a52cd && build_combo scratch-837-ours-combo-xf b3e04226 /content/comboX837 /content/vfUX837; then
  ( cd "$D837/verifast-patches" && cat 01-verifast-frontend-and-core.patch 02-refinement-checker-upstream-fixes.patch \
      | sha256sum | awk '{print $1}' ) > /content/vfUX837/.patch-sha256
  run_pr 837 "$D837" /content/vfUX837
fi
step "done"
