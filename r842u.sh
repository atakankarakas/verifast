#!/usr/bin/env bash
# r842u: does #842 (9f6ba4c) verify with the upstream versions of its VeriFast changes? Builds fork branch
# scratch-842-upstream-combo fdc505b5 (master + #1062 #1085 #1089 #1091 #1093 #1094 #1099 #1100 #1101 #1102 #1103
# #1104 #1105 #1106 + #842's changes that are in no upstream PR) and runs #842's verify.sh and negative suite with
# it, then VeriFast's Rust suite of that branch. Setup (toolchain, stock 26.10, vfdeps, decoder) comes from #842's
# own build.sh, whose output (/content/vf842) is also the reference build.
set -uo pipefail
G=/content/r842u
mkdir -p "$G"
exec > >(tee -a "$G/run.log") 2>&1
step() { echo; echo "=== $(date +%T) $*"; }
command -v rustup >/dev/null || curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh -s -- -y --profile minimal >/dev/null 2>&1
export PATH="$HOME/.cargo/bin:$PATH"
R=/content/r842; W=/content/w842; U=/content/vfU; T=/content/combo; TC=nightly-2026-09-25
step "checkout #842 9f6ba4c"
rm -rf "$R"; git init -q "$R"; git -C "$R" remote add origin https://github.com/atakankarakas/verify-rust-std.git
git -C "$R" sparse-checkout set --cone verifast-proofs library/alloc/src
git -C "$R" fetch -q --depth 1 --filter=blob:none origin 9f6ba4cabb45b100f7e4b1d2654fba14aaae8aa7 && git -C "$R" checkout -q FETCH_HEAD || { echo "CHECKOUT FAILED"; exit 1; }
D="$R/verifast-proofs/alloc/collections/btree/node.rs"; PD="$D/verifast-patches"
step "setup + reference build: #842 build.sh"
( VF_BUILD_WORK="$W" bash "$PD/build.sh" /content/vf842 ) > "$G/setup.log" 2>&1
echo "build.sh exit $?"; tail -2 "$G/setup.log"
STOCK="$W/verifast-26.10"; [ -x "$STOCK/bin/verifast" ] || STOCK="$HOME/.verifast/toolchains/verifast-26.10"
VFDEPS="$W/vfdeps-adf88dc"
step "clone and build scratch-842-upstream-combo"
rm -rf "$T"; git clone -q --depth 1 -b scratch-842-upstream-combo https://github.com/atakankarakas/verifast.git "$T"
h="$(git -C "$T" rev-parse --short=8 HEAD)"; echo "head $h"; [ "$h" = fdc505b5 ] || { echo "UNEXPECTED HEAD"; exit 1; }
(
  export PATH="$W/vf_decoder/bin:$VFDEPS/bin:$HOME/.cargo/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib" LIBRARY_PATH="$VFDEPS/lib" \
         OCAMLLIB="$VFDEPS/lib/ocaml" OCAMLFIND_CONF="$VFDEPS/etc/findlib.conf" \
         CAPNP_INCLUDE="$VFDEPS/include" CAPNP_INC_DIR="$VFDEPS/include" CAPNP="$VFDEPS/bin/capnp" RUSTUP_TOOLCHAIN="$TC"
  ( cd "$T/src/rust_frontend/vf_mir_exporter" && cargo +$TC build --release ) > "$G/fc.log" 2>&1 || { tail -30 "$G/fc.log"; exit 1; }
  ( cd "$T/src" && dune build -j "$(nproc)" vfconsole/vfconsole.exe refinement_checker/main.exe ) > "$G/fb.log" 2>&1 || { grep -v '^ *$' "$G/fb.log" | tail -40; exit 1; }
) || { echo "BUILD FAILED"; exit 1; }
rm -rf "$U"; mkdir -p "$U"; cp -a "$STOCK/bin" "$U/"; chmod -R u+w "$U/bin"
cp -f "$T/src/_build/default/vfconsole/vfconsole.exe" "$U/bin/verifast"
cp -f "$T/src/_build/default/refinement_checker/main.exe" "$U/bin/refinement-checker"
cp -f "$T/src/rust_frontend/vf_mir_exporter/target/release/vf_mir_exporter" "$U/bin/vf-rust-mir-exporter"
# Make #842's build.sh accept this toolchain as already built, so verify.sh uses it as is.
cat "$PD/01-verifast-frontend-and-core.patch" "$PD/02-mir-exporter-place-index-and-drop.patch" "$PD/03-refinement-checker-inlining.patch" \
  | sha256sum | awk '{print $1}' > "$U/.patch-sha256"
echo "combo build OK"
step "#842 verify.sh with the combo build"
( cd "$D" && VF_OUT_DIR="$U" VF_BUILD_WORK="$W" timeout 90m bash ./verify.sh ) > "$G/verify.log" 2>&1
echo "verify exit $?"
grep -a -E 'already installed|statements verified|errors found|PASSED|FAILED|rror' "$G/verify.log" | cut -c1-300 | tail -20
step "#842 negative suite with the combo build"
( cd "$D-negative" && VF_OUT_DIR="$U" VF_BUILD_WORK="$W" timeout 90m bash ./verify.sh ) > "$G/neg.log" 2>&1
echo "negative exit $?; rejected $(grep -a -c 'REJECTED' "$G/neg.log")"
grep -a -E 'FAILED|UNEXPECTED|PASSED' "$G/neg.log" | cut -c1-200 | tail -10
step "VeriFast Rust suite of the combo branch"
SYSROOT="$(rustup run "$TC" rustc --print sysroot)"
( cd "$T/tests/rust" && PATH="$U/bin:$VFDEPS/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 60m "$U/bin/mysh" -cpus "$(nproc)" < testsuite.mysh ) > "$G/rust.log" 2>&1
echo "rust exit $?; PASS $(grep -c '^PASS' "$G/rust.log"); $(tail -n 1 "$G/rust.log")"
grep -a -E '^FAIL' "$G/rust.log" | cut -c1-200
step "done"
