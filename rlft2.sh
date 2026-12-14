#!/usr/bin/env bash
# rlft2: #836/#837 combos with the #1088 erased-lifetime binding fix AND the #1090 is_lifetime fix (f65b34dd), which
# the xf/xg combos lacked (rlft: #836 then failed at macros.rs:1413 "must be a lifetime variable").
#   836 scratch-836-ours-combo-xi 44655cfa   837 scratch-837-ours-combo-xi e49bfbe7
# Then the #837 lib.rs:1084 placeholder: debug logs of the combo (scratch-837-combo-dbg 31b92cb9) and of #837's own
# VeriFast (scratch-o837-dbg a3c82673, full build).
set -uo pipefail
G=/content/rlft2
mkdir -p "$G"
exec > >(tee -a "$G/run.log") 2>&1
step() { echo; echo "=== $(date +%T) $*"; }
export PATH="$HOME/.cargo/bin:$PATH"
W=/content/w840; TC=nightly-2026-09-25; VFDEPS="$W/vfdeps-adf88dc"
STOCK="$W/verifast-26.10"; [ -x "$STOCK/bin/verifast" ] || STOCK="$HOME/.verifast/toolchains/verifast-26.10"
env_build() {
  export PATH="$W/vf_decoder/bin:$VFDEPS/bin:$HOME/.cargo/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib" LIBRARY_PATH="$VFDEPS/lib" \
         OCAMLLIB="$VFDEPS/lib/ocaml" OCAMLFIND_CONF="$VFDEPS/etc/findlib.conf" \
         CAPNP_INCLUDE="$VFDEPS/include" CAPNP_INC_DIR="$VFDEPS/include" CAPNP="$VFDEPS/bin/capnp" RUSTUP_TOOLCHAIN="$TC"
}
rebuild() { # tag sha T U
  local tag=$1 sha=$2 T=$3 U=$4
  step "$tag: rebuild at $sha in $T"
  git -C "$T" fetch -q --depth 1 https://github.com/atakankarakas/verifast.git "$sha" && git -C "$T" checkout -q FETCH_HEAD || { echo "FETCH FAILED"; return 1; }
  git -C "$T" log --oneline -1 | cut -c1-100
  ( env_build; cd "$T/src" && dune build -j "$(nproc)" vfconsole/vfconsole.exe refinement_checker/main.exe ) > "$G/fb-$tag.log" 2>&1 || { grep -a -B2 -A10 'Error' "$G/fb-$tag.log" | head -40; echo "BUILD FAILED"; return 1; }
  cp -a "$T/bin/rust/." "$U/bin/rust/"
  cp -f "$T/src/_build/default/vfconsole/vfconsole.exe" "$U/bin/verifast"
  cp -f "$T/src/_build/default/refinement_checker/main.exe" "$U/bin/refinement-checker"
  echo "build OK"
}
verify() { # tag D U [dbgfile]
  local tag=$1 D=$2 U=$3 dbg=${4:-}
  step "$tag verify.sh (15 min limit)"
  ( cd "$D" && VF_DBG_INFERRED="$dbg" VF_OUT_DIR="$U" VF_BUILD_WORK="$W" timeout 15m bash ./verify.sh ) > "$G/verify-$tag.log" 2>&1
  local rc=$?; echo "verify exit $rc"; echo $rc > "$G/rc-$tag"
  grep -a -E 'statements verified|errors found|PASSED|FAILED|rror|failwith|not yet supported|Completeness|refinement' "$G/verify-$tag.log" | cut -c1-400 | tail -12
}
D836=/content/r836/verifast-proofs/core/slice/iter.rs
D837=/content/r837/verifast-proofs/core/iter/adapters
rebuild 836 44655cfa7b56b3d7881d0af9fa294222ee9152b2 /content/comboX836 /content/vfUX836 && verify 836 "$D836" /content/vfUX836
rebuild 837 e49bfbe70eeef66cc2bd61ed90f3476725077474 /content/comboXG837 /content/vfUXG837 && verify 837 "$D837" /content/vfUXG837
if [ "$(cat "$G/rc-837")" != 0 ]; then
  rebuild c837dbg 31b92cb926c7ad02f124acbf3651cb6f2b308071 /content/comboXG837 /content/vfUXG837 && verify c837dbg "$D837" /content/vfUXG837 "$G/dbg-c837.txt"
  step "o837dbg: full build of scratch-o837-dbg"
  T=/content/dbgO837; U=/content/vfDbgO837
  rm -rf "$T"; git clone -q --depth 1 -b scratch-o837-dbg https://github.com/atakankarakas/verifast.git "$T"; git -C "$T" log --oneline -1 | cut -c1-100
  if ( env_build; ( cd "$T/src/rust_frontend/vf_mir_exporter" && cargo +$TC build --release ) > "$G/fc-o837.log" 2>&1 && ( cd "$T/src" && dune build -j "$(nproc)" vfconsole/vfconsole.exe refinement_checker/main.exe ) > "$G/fb-o837.log" 2>&1 ); then
    rm -rf "$U"; mkdir -p "$U"; cp -a "$STOCK/bin" "$U/"; chmod -R u+w "$U/bin"; cp -a "$T/bin/rust/." "$U/bin/rust/"
    cp -f "$T/src/_build/default/vfconsole/vfconsole.exe" "$U/bin/verifast"; cp -f "$T/src/_build/default/refinement_checker/main.exe" "$U/bin/refinement-checker"
    cp -f "$T/src/rust_frontend/vf_mir_exporter/target/release/vf_mir_exporter" "$U/bin/vf-rust-mir-exporter"
    ( cd "$D837/verifast-patches" && cat 01-verifast-frontend-and-core.patch 02-refinement-checker-upstream-fixes.patch | sha256sum | awk '{print $1}' ) > "$U/.patch-sha256"
    verify o837dbg "$D837" "$U" "$G/dbg-o837.txt"
  else
    echo "o837 BUILD FAILED"; tail -20 "$G/fc-o837.log"; grep -a -B2 -A10 'Error' "$G/fb-o837.log" | head -30
  fi
  for f in "$G/dbg-c837.txt" "$G/dbg-o837.txt"; do [ -f "$f" ] && echo "$f: $(wc -l < "$f") lines, $(grep -a -c 'VFDBG placeholder' "$f") placeholders"; done
fi
step "done"
