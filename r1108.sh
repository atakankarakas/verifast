#!/bin/bash
# Tests the trusted_safe_trait_contract change (#1108 conflict) for #837 and #836: each PR head
# plus its change (r1108/<n>.diff), then the proof's verify.sh and negative suite, as
# check-verifast-proofs.sh and check-verifast-proofs-negative.sh run them.
set -u
LOG=/content/r1108; mkdir -p $LOG
RUNS=/content/runs
ts(){ date -u +%H:%M:%S; }
echo "=== $(ts) setup"
if ! command -v rustup >/dev/null 2>&1 && [ ! -x $HOME/.cargo/bin/rustup ]; then
  curl -sSf https://sh.rustup.rs | sh -s -- -y --profile minimal --default-toolchain none > $LOG/rustup.log 2>&1
fi
. $HOME/.cargo/env
U=https://github.com/model-checking/verify-rust-std.git
for pr in 837:core/iter/adapters:96a260d716b22a98e21264f7050b56037c9a52cd:d38e708f10df0c20 836:core/slice/iter.rs:a8c4e60065ed0f140e43f8f87f0c126ce8251d7f:e7b34c767d5fa71f; do
  n=$(echo $pr | cut -d: -f1); d=verifast-proofs/$(echo $pr | cut -d: -f2)
  want=$(echo $pr | cut -d: -f3); psha=$(echo $pr | cut -d: -f4)
  R=/content/v$n; rm -rf $R; mkdir -p $R; cd $R; git init -q
  git fetch -q --depth 1 $U refs/pull/$n/head && git checkout -q FETCH_HEAD
  echo "$n head $(git rev-parse HEAD) (expected $want)"
  git apply --index $RUNS/r1108/$n.diff && echo "$n diff applied"
  echo "$n patch01 sha $(sha256sum $d/verifast-patches/01-verifast-frontend-and-core.patch | cut -c1-16) (expected $psha)"
  echo "=== $(ts) $n positive"
  (cd $d && bash verify.sh) > $LOG/$n-pos.log 2>&1; echo "$n positive exit $?"
  echo "=== $(ts) $n negative"
  (cd $d-negative && bash verify.sh) > $LOG/$n-neg.log 2>&1; echo "$n negative exit $?"
done
echo "=== $(ts) done"
