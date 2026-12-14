#!/usr/bin/env bash
# r842g: #842 with G1' (patch 01's verifast.ml struct-local change replaced by the lines of verifast#1105).
# Checks out #842's pushed head 89243ed, applies r842g.diff (local commit 9f6ba4c), then from a clean work dir:
# verify.sh (builds the patched VeriFast), the negative suite, the repo's other proofs, and VeriFast 26.10's own
# Rust and C/Java test suites with the patched build.
set -uo pipefail
G=/content/r842g
mkdir -p "$G"
exec > >(tee -a "$G/run.log") 2>&1
step() { echo; echo "=== $(date +%T) $*"; }
command -v rustup >/dev/null || curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh -s -- -y --profile minimal >/dev/null 2>&1
export PATH="$HOME/.cargo/bin:$PATH"
RUNS=0d2956c43ab4a760a0ac1922a2599169a03b72ae
R=/content/r842; W=/content/w842g; O=/content/vf842g
step "checkout #842 89243ed and apply r842g.diff"
rm -rf "$R" "$W" "$O"; git init -q "$R"; git -C "$R" remote add origin https://github.com/atakankarakas/verify-rust-std.git
git -C "$R" sparse-checkout set --cone verifast-proofs library/alloc/src
git -C "$R" fetch -q --depth 1 --filter=blob:none origin 89243ed8f02ae376c7baf44c2febc876c842ec97 && git -C "$R" checkout -q FETCH_HEAD || { echo "CHECKOUT FAILED"; exit 1; }
curl -sfL "https://raw.githubusercontent.com/atakankarakas/verifast/$RUNS/r842g.diff" -o "$G/r842g.diff" || { echo "DIFF FETCH FAILED"; exit 1; }
git -C "$R" apply "$G/r842g.diff" && echo "diff applied" || { echo "APPLY FAILED"; exit 1; }
D="$R/verifast-proofs/alloc/collections/btree/node.rs"
sha256sum "$D/verifast-patches/01-verifast-frontend-and-core.patch" "$D/TRUSTED-BASE.md" | cut -c1-16,65-
echo "expect d18ea6849cf18025 (01) and 94b0e794e58e398e (TRUSTED-BASE)"
export VF_OUT_DIR="$O" VF_BUILD_WORK="$W"
step "verify.sh (builds the patched VeriFast from scratch)"
( cd "$D" && timeout 100m bash ./verify.sh ) > "$G/verify.log" 2>&1
echo "verify exit $?"
grep -a -E 'Applying|Successfully built|audit|statements verified|errors found|PASSED|FAILED|ERROR|error' "$G/verify.log" | cut -c1-200 | tail -25
step "negative suite"
( cd "$D-negative" && timeout 90m bash ./verify.sh ) > "$G/neg.log" 2>&1
echo "negative exit $?"
grep -a -E 'REJECTED|FAILED|UNEXPECTED|PASSED' "$G/neg.log" | cut -c1-160 | tail -30
TC=nightly-2026-09-25; SYSROOT="$(rustup run "$TC" rustc --print sysroot)"
step "the repo's other proofs with the patched build"
for P in alloc/collections/linked_list.rs alloc/collections/linked_list.rs-negative alloc/raw_vec/mod.rs; do
  L="$G/$(echo "$P" | tr '/' '_').log"
  ( cd "$R/verifast-proofs/$P" && PATH="$O/bin:$PATH" LD_LIBRARY_PATH="$O/bin:$SYSROOT/lib" timeout 30m bash ./verify.sh ) > "$L" 2>&1
  echo "$P exit $?: $(grep -a -E 'errors found|error' "$L" | tail -2 | cut -c1-160 | tr '\n' ' ')"
done
step "VeriFast's own test suites with the patched build"
VFDEPS="$W/vfdeps-adf88dc"; SRC="$W/verifast-src"; MYSH="$O/bin/mysh"; NPROC="$(nproc)"
git -C "$SRC" status --short | head -12
export PATH="$VFDEPS/bin:$PATH"
( cd "$SRC/tests/rust" && PATH="$O/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 60m "$MYSH" -cpus "$NPROC" < testsuite.mysh ) > "$G/rust.log" 2>&1
echo "rust exit $?; PASS $(grep -c '^PASS' "$G/rust.log"); $(tail -n 1 "$G/rust.log")"
grep -a -E '^FAIL' "$G/rust.log" | cut -c1-200
( cd "$SRC" && PATH="$O/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 75m "$MYSH" -cpus "$NPROC" < testsuite.mysh ) > "$G/root.log" 2>&1
echo "root exit $?; PASS $(grep -c '^PASS' "$G/root.log"); $(tail -n 1 "$G/root.log")"
grep -a -E '^FAIL' "$G/root.log" | cut -c1-200
step "done"
