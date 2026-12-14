#!/usr/bin/env bash
# rlft5: Rust suite on the #837 xk combo (7b7d7438: #1086's address-taken array guard narrowed back to #837's
# RefType case) after rlft4.sh is done, to see whether any #1086 test depends on the broader guard.
set -uo pipefail
G=/content/rlft5
mkdir -p "$G"
exec > >(tee -a "$G/run.log") 2>&1
step() { echo; echo "=== $(date +%T) $*"; }
export PATH="$HOME/.cargo/bin:$PATH"
W=/content/w840; TC=nightly-2026-09-25; VFDEPS="$W/vfdeps-adf88dc"
SYSROOT="$(rustup run "$TC" rustc --print sysroot)"
while ! grep -a -q -E '^=== [0-9:]+ done$' /content/rlft4.out; do sleep 30; done
U=/content/vfUXG837; T=/content/comboXG837
step "837 xk: $(git -C "$T" log --oneline -1 | cut -c1-90)"
( cd "$T/tests/rust" && PATH="$U/bin:$VFDEPS/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 75m "$U/bin/mysh" -cpus "$(nproc)" < testsuite.mysh ) > "$G/suite-837.log" 2>&1
echo "exit $?; PASS $(grep -c '^PASS' "$G/suite-837.log"); $(tail -n 1 "$G/suite-837.log")"
grep -a -E '^FAIL' "$G/suite-837.log" | cut -c1-200
grep -a -B2 -A6 -E 'error|Error' "$G/suite-837.log" | grep -a -v '^PASS' | cut -c1-250 | head -40
step "done"
