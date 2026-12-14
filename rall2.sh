#!/bin/bash
# rall.sh plus the local, unpushed commits of #840 (faad2c46), #837 (93fe53bb, 69e0df39) and #836 (2bf62d54, f0c9ceaa),
# applied from rall2/<n>.diff (expected merged tree 1d6579602f6ce38570175c19e77fb334dd2e301d).
# Reproduces the VeriFast CI of verify-rust-std main after #842, #840, #837 and #836 are all merged:
# the merged tree (expected git tree d7d975ecddfe9e441e48db1e03b13997d7dab767) is built from the four
# upstream PR heads plus the merged versions of the three shared scripts, then the positive and negative
# checks run exactly as the VeriFast workflows run them.
set -u
LOG=/content/rall2; mkdir -p $LOG
ts(){ date -u +%H:%M:%S; }
echo "=== $(ts) setup"
if ! command -v rustup >/dev/null 2>&1 && [ ! -x $HOME/.cargo/bin/rustup ]; then
  curl -sSf https://sh.rustup.rs | sh -s -- -y --profile minimal --default-toolchain none > $LOG/rustup.log 2>&1
fi
. $HOME/.cargo/env
R=/content/vrsall2; rm -rf $R; mkdir -p $R; cd $R; git init -q
U=https://github.com/model-checking/verify-rust-std.git
git fetch -q --depth 1 $U refs/pull/842/head && git checkout -q FETCH_HEAD
echo "842 head $(git rev-parse FETCH_HEAD)"
for pr in 840:core/slice/mod.rs 837:core/iter/adapters 836:core/slice/iter.rs; do
  n=${pr%%:*}; d=verifast-proofs/${pr#*:}
  git fetch -q --depth 1 $U refs/pull/$n/head
  echo "$n head $(git rev-parse FETCH_HEAD)"
  git checkout -q FETCH_HEAD -- $d $d-negative
done
echo 'IyEvYmluL2Jhc2gKCnNldCAtZSAteAoKY2QgIiQoZGlybmFtZSAiJDAiKSIKCmV4cG9ydCBQQVRIPWBwd2RgOiRQQVRICgpjZCBhbGxvYwogIGNkIGNvbGxlY3Rpb25zCiAgICBjZCBsaW5rZWRfbGlzdC5ycwogICAgICBiYXNoIHZlcmlmeS5zaAogICAgY2QgLi4KICAgIGNkIGJ0cmVlCiAgICAgIGNkIG5vZGUucnMKICAgICAgICBiYXNoIHZlcmlmeS5zaAogICAgICBjZCAuLgogICAgY2QgLi4KICBjZCAuLgogIGNkIHJhd192ZWMKICAgIGNkIG1vZC5ycwogICAgICBiYXNoIHZlcmlmeS5zaAogICAgY2QgLi4KICBjZCAuLgpjZCAuLgoKY2QgY29yZQogIGNkIHNsaWNlCiAgICBjZCBtb2QucnMKICAgICAgYmFzaCB2ZXJpZnkuc2gKICAgIGNkIC4uCiAgY2QgLi4KICBjZCBpdGVyCiAgICBjZCBhZGFwdGVycwogICAgICBiYXNoIHZlcmlmeS5zaAogICAgY2QgLi4KICBjZCAuLgogIGNkIHNsaWNlCiAgICBjZCBpdGVyLnJzCiAgICAgIGJhc2ggdmVyaWZ5LnNoCiAgICBjZCAuLgogIGNkIC4uCmNkIC4uCg==' | base64 -d > verifast-proofs/check-verifast-proofs.sh
echo 'IyEvYmluL2Jhc2gKCnNldCAtZSAteAoKY2QgIiQoZGlybmFtZSAiJDAiKSIKZXhwb3J0IFBBVEg9YHB3ZGA6JFBBVEgKCmNkIGFsbG9jCiAgY2QgY29sbGVjdGlvbnMKICAgIGNkIGxpbmtlZF9saXN0LnJzLW5lZ2F0aXZlCiAgICAgIGJhc2ggdmVyaWZ5LnNoCiAgICBjZCAuLgogICAgY2QgYnRyZWUKICAgICAgY2Qgbm9kZS5ycy1uZWdhdGl2ZQogICAgICAgIGJhc2ggdmVyaWZ5LnNoCiAgICAgIGNkIC4uCiAgICBjZCAuLgogIGNkIC4uCmNkIC4uCgpjZCBjb3JlCiAgY2Qgc2xpY2UKICAgIGNkIG1vZC5ycy1uZWdhdGl2ZQogICAgICBiYXNoIHZlcmlmeS5zaAogICAgY2QgLi4KICBjZCAuLgpjZCAuLgpjZCBjb3JlCiAgY2QgaXRlcgogICAgY2QgYWRhcHRlcnMtbmVnYXRpdmUKICAgICAgYmFzaCB2ZXJpZnkuc2gKICAgIGNkIC4uCiAgY2QgLi4KY2QgLi4KY2QgY29yZQogIGNkIHNsaWNlCiAgICBjZCBpdGVyLnJzLW5lZ2F0aXZlCiAgICAgIGJhc2ggdmVyaWZ5LnNoCiAgICBjZCAuLgogIGNkIC4uCmNkIC4uCg==' | base64 -d > verifast-proofs/check-verifast-proofs-negative.sh
echo 'IyEvYmluL2Jhc2gKCnNldCAtZSAteAoKY2QgIiQoZGlybmFtZSAiJDAiKSIKZXhwb3J0IFBBVEg9YHB3ZGA6JFBBVEgKCnBhdGNoX3Byb29mKCkgewogIGlmICEgZ2l0IGRpZmYgLS1xdWlldCAuOyB0aGVuCiAgICBlY2hvICJEaXJlY3Rvcnkgbm90IGNsZWFuLiBQbGVhc2Ugc3Rhc2ggY2hhbmdlcyBhbmQgdHJ5IGFnYWluIgogIGVsc2UKICAgIGJhc2ggdXBkYXRlLnNoICYmIGJhc2ggdmVyaWZ5LnNoIHx8IGdpdCByZXN0b3JlIC4KICBmaQp9CgpwdXNoZCBhbGxvYy9jb2xsZWN0aW9ucy9saW5rZWRfbGlzdC5ycwogIHBhdGNoX3Byb29mCnBvcGQKcHVzaGQgYWxsb2MvY29sbGVjdGlvbnMvbGlua2VkX2xpc3QucnMtbmVnYXRpdmUKICBwYXRjaF9wcm9vZgpwb3BkCnB1c2hkIGFsbG9jL2NvbGxlY3Rpb25zL2J0cmVlL25vZGUucnMKICBwYXRjaF9wcm9vZgpwb3BkCnB1c2hkIGFsbG9jL2NvbGxlY3Rpb25zL2J0cmVlL25vZGUucnMtbmVnYXRpdmUKICBwYXRjaF9wcm9vZgpwb3BkCnB1c2hkIGFsbG9jL3Jhd192ZWMvbW9kLnJzCiAgcGF0Y2hfcHJvb2YKcG9wZApwdXNoZCBjb3JlL3NsaWNlL21vZC5ycwogIHBhdGNoX3Byb29mCnBvcGQKcHVzaGQgY29yZS9zbGljZS9tb2QucnMtbmVnYXRpdmUKICBwYXRjaF9wcm9vZgpwb3BkCnB1c2hkIGNvcmUvaXRlci9hZGFwdGVycwogIHBhdGNoX3Byb29mCnBvcGQKcHVzaGQgY29yZS9pdGVyL2FkYXB0ZXJzLW5lZ2F0aXZlCiAgcGF0Y2hfcHJvb2YKcG9wZApwdXNoZCBjb3JlL3NsaWNlL2l0ZXIucnMKICBwYXRjaF9wcm9vZgpwb3BkCnB1c2hkIGNvcmUvc2xpY2UvaXRlci5ycy1uZWdhdGl2ZQogIHBhdGNoX3Byb29mCnBvcGQK' | base64 -d > verifast-proofs/patch-verifast-proofs.sh
git add -A >/dev/null; echo "merged tree $(git write-tree) (expected d7d975ecddfe9e441e48db1e03b13997d7dab767)"
for n in 840 837 836; do git apply --index /content/runs/rall2/$n.diff 2>/dev/null && echo "$n diff applied" || { echo "$n diff FAILED"; exit 1; }; done
echo "new merged tree $(git write-tree) (expected 1d6579602f6ce38570175c19e77fb334dd2e301d)"
echo "=== $(ts) positive (check-verifast-proofs.sh)"
bash verifast-proofs/check-verifast-proofs.sh > $LOG/pos.log 2>&1; echo "positive exit $?"
echo "=== $(ts) negative (check-verifast-proofs-negative.sh)"
bash verifast-proofs/check-verifast-proofs-negative.sh > $LOG/neg.log 2>&1; echo "negative exit $?"
echo "=== $(ts) done"
grep -a -E 'CHALLENGE 1[0-9] VERIFICATION|errors found|completeness|NEGATIVE SUITE SUMMARY|passed \(rejected\)|FAIL' $LOG/pos.log $LOG/neg.log | cut -c1-200 | tail -40
