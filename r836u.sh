#!/usr/bin/env bash
# r836u: does #836 (a8c4e600) verify with master + our open PRs + the rest of its patches? Builds fork branch
# ${COMBO_BRANCH:-scratch-836-ours-combo} (by default: master 0a83dba4 + our open PRs #1083-#1114 + #836's patches merged; formerly
# scratch-840-upstream-combo (master 0a83dba4 + our open PRs #1083-#1114 + #1062 + #1048 #1061 #1063 #1074 #1075 #1076,
# merge conflicts resolved, nothing else) and runs #840's verify.sh and negative suite with it, then VeriFast's Rust
# suite and root C/Java suite of that branch. Setup (toolchain, stock 26.10, vfdeps, decoder) comes from #840's own
# build.sh, whose output (/content/vf840) is also the reference build; it is skipped if already there.
# Re-run after pushing fixes to the branch: only the combo is re-fetched and rebuilt (dune is incremental).
set -uo pipefail
G=/content/r836u
mkdir -p "$G"
exec > >(tee -a "$G/run.log") 2>&1
step() { echo; echo "=== $(date +%T) $*"; }
command -v rustup >/dev/null || curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh -s -- -y --profile minimal >/dev/null 2>&1
export PATH="$HOME/.cargo/bin:$PATH"
R=/content/r836; W=/content/w840; U=/content/vfU836; T=/content/combo836; TC=nightly-2026-09-25
D="$R/verifast-proofs/core/slice/iter.rs"; PD="$D/verifast-patches"
if [ ! -d "$D" ]; then
  step "checkout #836 a8c4e600"
  rm -rf "$R"; git init -q "$R"; git -C "$R" remote add origin https://github.com/atakankarakas/verify-rust-std.git
  git -C "$R" sparse-checkout set --cone verifast-proofs library
  git -C "$R" fetch -q --depth 1 --filter=blob:none origin a8c4e60065ed0f140e43f8f87f0c126ce8251d7f 2>/dev/null \
    || git -C "$R" fetch -q --depth 1 --filter=blob:none origin feat/challenge-18-slice-iter-verifast
  git -C "$R" checkout -q FETCH_HEAD || { echo "CHECKOUT FAILED"; exit 1; }
fi
echo "#836 head $(git -C "$R" rev-parse --short=10 HEAD)"
[ "$(git -C "$R" rev-parse --short=10 HEAD)" = a8c4e60065 ] || { echo "UNEXPECTED #836 HEAD"; exit 1; }
if [ ! -d /content/w840/vfdeps-adf88dc ]; then echo "needs /content/w840 from r840u.sh (setup)"; exit 1; fi
if false; then
  step "setup + reference build: #840 build.sh"
  ( VF_BUILD_WORK="$W" bash "$PD/build.sh" /content/vf840 ) > "$G/setup.log" 2>&1
  echo "build.sh exit $?"; tail -2 "$G/setup.log"
fi
STOCK="$W/verifast-26.10"; [ -x "$STOCK/bin/verifast" ] || STOCK="$HOME/.verifast/toolchains/verifast-26.10"
VFDEPS="$W/vfdeps-adf88dc"
step "fetch and build ${COMBO_BRANCH:-scratch-836-ours-combo}"
if [ -d "$T/.git" ]; then
  git -C "$T" fetch -q origin ${COMBO_BRANCH:-scratch-836-ours-combo} && git -C "$T" reset -q --hard FETCH_HEAD
else
  git clone -q --depth 1 -b ${COMBO_BRANCH:-scratch-836-ours-combo} https://github.com/atakankarakas/verifast.git "$T"
fi
echo "combo head $(git -C "$T" rev-parse --short=8 HEAD)"
(
  export PATH="$W/vf_decoder/bin:$VFDEPS/bin:$HOME/.cargo/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib" LIBRARY_PATH="$VFDEPS/lib" \
         OCAMLLIB="$VFDEPS/lib/ocaml" OCAMLFIND_CONF="$VFDEPS/etc/findlib.conf" \
         CAPNP_INCLUDE="$VFDEPS/include" CAPNP_INC_DIR="$VFDEPS/include" CAPNP="$VFDEPS/bin/capnp" RUSTUP_TOOLCHAIN="$TC"
  ( cd "$T/src/rust_frontend/vf_mir_exporter" && cargo +$TC build --release ) > "$G/fc.log" 2>&1 || { grep -a -E '^(error|warning: unused)|-->' "$G/fc.log" | head -40; tail -20 "$G/fc.log"; exit 1; }
  ( cd "$T/src" && dune build -j "$(nproc)" vfconsole/vfconsole.exe refinement_checker/main.exe ) > "$G/fb.log" 2>&1 || { grep -v '^ *$' "$G/fb.log" | head -80; exit 1; }
) || { echo "BUILD FAILED"; exit 1; }
rm -rf "$U"; mkdir -p "$U"; cp -a "$STOCK/bin" "$U/"; chmod -R u+w "$U/bin"
cp -a "$T/bin/rust/." "$U/bin/rust/"
cp -f "$T/src/_build/default/vfconsole/vfconsole.exe" "$U/bin/verifast"
cp -f "$T/src/_build/default/refinement_checker/main.exe" "$U/bin/refinement-checker"
cp -f "$T/src/rust_frontend/vf_mir_exporter/target/release/vf_mir_exporter" "$U/bin/vf-rust-mir-exporter"
# Make #836's build.sh accept this toolchain as already built, so verify.sh uses it as is.
( cd "$PD" && cat 01-verifast-frontend-and-core.patch 02-refinement-checker.patch 03-slice-metadata-bounds.patch | sha256sum | awk '{print $1}' ) > "$U/.patch-sha256"
echo "combo build OK"
step "#836 verify.sh with the combo build"
( cd "$D" && VF_OUT_DIR="$U" VF_BUILD_WORK="$W" timeout 60m bash ./verify.sh ) > "$G/verify.log" 2>&1
echo "verify exit $?"
grep -a -E 'already installed|statements verified|errors found|PASSED|FAILED|rror|failwith|not yet supported|Todo' "$G/verify.log" | cut -c1-400 | tail -25
if [ "${SKIP_SUITES:-0}" != 1 ]; then
  step "#836 negative suite with the combo build"
  ( cd "$D-negative" && VF_OUT_DIR="$U" VF_BUILD_WORK="$W" timeout 90m bash ./verify.sh ) > "$G/neg.log" 2>&1
  echo "negative exit $?; rejected $(grep -a -c 'REJECTED' "$G/neg.log")"
  grep -a -E 'FAILED|UNEXPECTED|PASSED' "$G/neg.log" | cut -c1-200 | tail -10
  SYSROOT="$(rustup run "$TC" rustc --print sysroot)"
  step "VeriFast Rust suite of the combo branch"
  ( cd "$T/tests/rust" && PATH="$U/bin:$VFDEPS/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 60m "$U/bin/mysh" -cpus "$(nproc)" < testsuite.mysh ) > "$G/rust.log" 2>&1
  echo "rust exit $?; PASS $(grep -c '^PASS' "$G/rust.log"); $(tail -n 1 "$G/rust.log")"
  grep -a -E '^FAIL' "$G/rust.log" | cut -c1-200
  step "root C/Java suite of the combo branch"
  ( cd "$T" && PATH="$U/bin:$VFDEPS/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 75m "$U/bin/mysh" -cpus "$(nproc)" < testsuite.mysh ) > "$G/root.log" 2>&1
  echo "root exit $?; PASS $(grep -c '^PASS' "$G/root.log"); $(tail -n 1 "$G/root.log")"
  grep -a -E '^FAIL' "$G/root.log" | cut -c1-200
fi
step "done"
