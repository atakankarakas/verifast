#!/usr/bin/env bash
# rfix: the combos with three fixes for interactions between our open upstream PRs (fork commit "Fix three
# interactions between our open upstream PRs"):
#   A. scratch-842-ours-combo-fix (30ad4955 = cddbc3be + fixes): #842 9f6ba4c verify.sh + negatives, Rust suite, root suite
#   B. scratch-840-ours-combo-fix (b669f6e0 = 595dd0fd + fixes): #840 e194a6db verify.sh + negatives, Rust suite
# Each combo's bin/rust (prelude) is copied into its toolchain. Setup (toolchain, stock 26.10, vfdeps, decoder) comes from
# #840's own build.sh, as in r840u.sh.
set -uo pipefail
G=/content/rfix
mkdir -p "$G"
exec > >(tee -a "$G/run.log") 2>&1
step() { echo; echo "=== $(date +%T) $*"; }
command -v rustup >/dev/null || curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh -s -- -y --profile minimal >/dev/null 2>&1
export PATH="$HOME/.cargo/bin:$PATH"
W=/content/w840; TC=nightly-2026-09-25
checkout() { # dir sha cone...
  local dir=$1 sha=$2; shift 2
  rm -rf "$dir"; git init -q "$dir"; git -C "$dir" remote add origin https://github.com/atakankarakas/verify-rust-std.git
  git -C "$dir" sparse-checkout set --cone "$@"
  git -C "$dir" fetch -q --depth 1 --filter=blob:none origin "$sha" && git -C "$dir" checkout -q FETCH_HEAD || { echo "CHECKOUT FAILED $sha"; exit 1; }
}
R840=/content/r840; D840="$R840/verifast-proofs/core/slice/mod.rs"
[ -d "$D840" ] || { step "checkout #840 e194a6db"; checkout "$R840" e194a6db167df08eff3e173dc885c7958a0966df verifast-proofs library; }
if [ ! -x /content/vf840/bin/verifast ]; then
  step "setup: #840 build.sh"
  ( VF_BUILD_WORK="$W" bash "$D840/verifast-patches/build.sh" /content/vf840 ) > "$G/setup.log" 2>&1
  echo "build.sh exit $?"; tail -2 "$G/setup.log"
fi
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
run_pr() { # tag D U
  local tag=$1 D=$2 U=$3
  step "$tag verify.sh"
  ( cd "$D" && VF_OUT_DIR="$U" VF_BUILD_WORK="$W" timeout 90m bash ./verify.sh ) > "$G/verify-$tag.log" 2>&1
  echo "verify exit $?"
  grep -a -E 'already installed|statements verified|errors found|PASSED|FAILED|rror|failwith|not yet supported' "$G/verify-$tag.log" | cut -c1-400 | tail -20
  step "$tag negative suite"
  ( cd "$D-negative" && VF_OUT_DIR="$U" VF_BUILD_WORK="$W" timeout 90m bash ./verify.sh ) > "$G/neg-$tag.log" 2>&1
  echo "negative exit $?; rejected $(grep -a -c 'REJECTED' "$G/neg-$tag.log")"
  grep -a -E 'FAILED|UNEXPECTED|PASSED' "$G/neg-$tag.log" | cut -c1-200 | tail -10
}
suite() { # tag dir U
  local tag=$1 dir=$2 U=$3
  step "$tag: suite in $dir"
  ( cd "$dir" && PATH="$U/bin:$VFDEPS/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 75m "$U/bin/mysh" -cpus "$(nproc)" < testsuite.mysh ) > "$G/suite-$tag.log" 2>&1
  echo "exit $?; PASS $(grep -c '^PASS' "$G/suite-$tag.log"); $(tail -n 1 "$G/suite-$tag.log")"
  grep -a -E '^FAIL' "$G/suite-$tag.log" | cut -c1-200
}

# A. #842
R842=/content/r842; D842="$R842/verifast-proofs/alloc/collections/btree/node.rs"
step "checkout #842 9f6ba4c"; checkout "$R842" 9f6ba4cabb45b100f7e4b1d2654fba14aaae8aa7 verifast-proofs library/alloc/src
UA=/content/vfUfixA; TA=/content/comboFixA
if build_combo scratch-842-ours-combo-fix 30ad4955 "$TA" "$UA"; then
  ( cd "$D842/verifast-patches" && cat 01-verifast-frontend-and-core.patch 02-mir-exporter-place-index-and-drop.patch \
      03-refinement-checker-inlining.patch | sha256sum | awk '{print $1}' ) > "$UA/.patch-sha256"
  run_pr 842 "$D842" "$UA"
  suite 842-rust "$TA/tests/rust" "$UA"
  suite 842-root "$TA" "$UA"
fi

# B. #840
UB=/content/vfUfixB; TB=/content/comboFixB
if build_combo scratch-840-ours-combo-fix b669f6e0 "$TB" "$UB"; then
  ( cd "$D840/verifast-patches" && cat 01-verifast-frontend-and-core.patch 02-refinement-checker-upstream-fixes.patch \
      03-rust-slice-ref-param-validity.patch 04-rust-bool-bitwise-ops.patch 05-rust-trait-impl-specs.patch \
      | sha256sum | awk '{print $1}' ) > "$UB/.patch-sha256"
  run_pr 840 "$D840" "$UB"
  suite 840-rust "$TB/tests/rust" "$UB"
fi
# C. the tests that the fix commits add on their own PR heads, with the A build
if [ -x "$UA/bin/verifast" ]; then
  step "fix branches' tests with the A build"
  mkdir -p /content/rfix/t && cd /content/rfix/t
  for spec in wip/fix-1086-auto-close-targs:nested_array_points_to.rs wip/fix-1106-array-roundtrip:array_values.rs; do
    br=${spec%%:*}; f=${spec#*:}
    curl -fsSL "https://raw.githubusercontent.com/atakankarakas/verifast/$br/tests/rust/purely_unsafe/$f" -o "$f" || { echo "FETCH FAILED $spec"; continue; }
    echo "## $br $f: $(PATH="$UA/bin:$VFDEPS/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 300 verifast "$f" 2>&1 | tail -n 1)"
  done
fi
step "done"
