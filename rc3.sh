#!/usr/bin/env bash
# Does the refinement-checker accept `let r = Range::from(*self); r.is_in_bounds(len)` for the original
# `Range::from(*self).is_in_bounds(len)` (and likewise for the other three range:: methods)? Runs on a copy.
set -uo pipefail
export PATH="$HOME/.cargo/bin:$PATH"
D=/content/g840/r/verifast-proofs/core/slice/mod.rs; C=/content/rc3
rm -rf "$C"; mkdir -p "$C/out"; cp -a "$D/original" "$D/verified" "$C/"
python3 -I - "$C/verified/slice/mod.rs" <<'PY'
import sys
p=sys.argv[1]; s=open(p).read()
reps=[
("""    fn is_in_bounds(&self, len: usize) -> bool {
        Range::from(*self).is_in_bounds(len)
    }""","""    fn is_in_bounds(&self, len: usize) -> bool {
        let r = Range::from(*self);
        r.is_in_bounds(len)
    }"""),
("""    fn is_overlapping(&self, other: &Self) -> bool {
        Range::from(*self).is_overlapping(&Range::from(*other))
    }""","""    fn is_overlapping(&self, other: &Self) -> bool {
        let a = Range::from(*self);
        let b = Range::from(*other);
        a.is_overlapping(&b)
    }"""),
("""    fn is_in_bounds(&self, len: usize) -> bool {
        RangeInclusive::from(*self).is_in_bounds(len)
    }""","""    fn is_in_bounds(&self, len: usize) -> bool {
        let r = RangeInclusive::from(*self);
        r.is_in_bounds(len)
    }"""),
("""    fn is_overlapping(&self, other: &Self) -> bool {
        RangeInclusive::from(*self).is_overlapping(&RangeInclusive::from(*other))
    }""","""    fn is_overlapping(&self, other: &Self) -> bool {
        let a = RangeInclusive::from(*self);
        let b = RangeInclusive::from(*other);
        a.is_overlapping(&b)
    }"""),
]
for a,b in reps:
    assert s.count(a)==1, a
    s=s.replace(a,b)
open(p,'w').write(s); print("rewrote 4 methods")
PY
TC=nightly-2026-09-25; SYSROOT="$(rustup run "$TC" rustc --print sysroot)"
LIB_DIR=/content/g840/r/library/target/vf_sysroot_slice_mod/lib/rustlib/x86_64-unknown-linux-gnu/lib
for MODE in on off; do
  RUSTC_ARGS="--edition=2024 --crate-type=lib --crate-name=vrs_slice_mod --out-dir $C/out -C debug-assertions=$MODE --extern core=$LIB_DIR/libcore_noslice.rlib --extern safety=$LIB_DIR/libsafety.so -L dependency=$LIB_DIR -Z force-unstable-if-unmarked -A warnings"
  ( cd "$C" && LD_LIBRARY_PATH="/content/vfh/bin:$SYSROOT/lib" /content/vfh/bin/refinement-checker --rustc-args "$RUSTC_ARGS" original/lib.rs verified/lib.rs ) > "$C/rc-$MODE.log" 2>&1
  echo "refinement-checker ($MODE) exit $?: $(tail -n 3 "$C/rc-$MODE.log" | cut -c1-200 | tr '\n' ' ')"
done
