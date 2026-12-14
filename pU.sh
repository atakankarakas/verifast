#!/usr/bin/env bash
# Generic trait impls: does each build check them against the trait's spec, and does it still accept valid ones?
# Builds the fork heads Q 52e543da, P2 f7a212b8 (= P + Q + primitive self) and P f14fb940 and runs the gen_*.rs probes
# on them, on stock 26.10, and on the #837/#840 patched builds left by aud.sh. Run after aud.sh (uses /content/w840).
set -uo pipefail
G=/content/aud; N=pU
mkdir -p "$G/$N"
exec > >(tee -a "$G/$N.log") 2>&1
step() { echo; echo "=== $(date +%T) $*"; }
W=/content/w840; STOCK="$W/verifast-26.10"; VFDEPS="$W/vfdeps-adf88dc"; TC=nightly-2026-09-25
[ -x "$STOCK/bin/verifast" ] || STOCK="$HOME/.verifast/toolchains/verifast-26.10"
export PATH="$W/vf_decoder/bin:$VFDEPS/bin:$HOME/.cargo/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib" LIBRARY_PATH="$VFDEPS/lib" \
       OCAMLLIB="$VFDEPS/lib/ocaml" OCAMLFIND_CONF="$VFDEPS/etc/findlib.conf" \
       CAPNP_INCLUDE="$VFDEPS/include" CAPNP_INC_DIR="$VFDEPS/include" CAPNP="$VFDEPS/bin/capnp" RUSTUP_TOOLCHAIN="$TC"
SYSROOT="$(rustup run "$TC" rustc --print sysroot)"; NPROC="$(nproc)"
PROBES=/content/pU-probes
rm -rf "$PROBES"; mkdir -p "$PROBES"
for f in gen_root_ok.rs gen_root_bad.rs gen_mod_ok.rs gen_mod_bad.rs gen_self_ok.rs gen_self_bad.rs; do
  curl -sfL "https://raw.githubusercontent.com/atakankarakas/verifast/scratch-colab-runs/probes/$f" -o "$PROBES/$f" || { echo "probe $f missing"; exit 1; }
done
sha256sum "$PROBES"/*.rs | cut -c1-12,65-
vf() { LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" "$1/bin/verifast" ${@:2} 2>&1 | grep -a -E 'error|errors found|note' | head -3 | sed 's/ (target: x86_64-unknown-linux-gnu (LP64))//' | cut -c1-220; echo "exit ${PIPESTATUS[0]}"; }
probe_all() { cd "$PROBES"; local t; for t in *.rs; do echo "--- $1 $t"; vf "$2" "$t"; done; }
step "stock 26.10 ($STOCK)"; probe_all stock "$STOCK"
for n in 837 840; do [ -x "/content/vf$n/bin/verifast" ] && { step "#$n patched build"; probe_all "pr$n" "/content/vf$n"; }; done
run_branch() {
  local name="$1" branch="$2" head="$3"
  local T="/content/vf$name" P="/content/vf${name}p"
  step "$name: clone $branch"
  rm -rf "$T"; git clone -q --depth 6 -b "$branch" https://github.com/atakankarakas/verifast.git "$T"
  local h; h="$(git -C "$T" rev-parse --short=8 HEAD)"; echo "head $h"; [ "$h" = "$head" ] || { echo "UNEXPECTED HEAD"; return 1; }
  step "$name: build"
  ( cd "$T/src/rust_frontend/vf_mir_exporter" && cargo +$TC build --release ) > "$G/$N/$name-fc.log" 2>&1 || { tail -30 "$G/$N/$name-fc.log"; return 1; }
  ( cd "$T/src" && dune build -j "$NPROC" vfconsole/vfconsole.exe ) > "$G/$N/$name-fb.log" 2>&1 || { grep -v '^ *$' "$G/$N/$name-fb.log" | tail -30; return 1; }
  rm -rf "$P"; mkdir -p "$P"; cp -a "$STOCK/bin" "$P/"; chmod -R u+w "$P/bin"
  rm -rf "$P/bin/rust" && cp -a "$T/bin/rust" "$P/bin/rust"
  cp -f "$T/src/_build/default/vfconsole/vfconsole.exe" "$P/bin/verifast"
  cp -f "$T/src/rust_frontend/vf_mir_exporter/target/release/vf_mir_exporter" "$P/bin/vf-rust-mir-exporter"
  echo "build OK"
  step "$name: probes"; probe_all "$name" "$P"
  rm -rf "$T/src/_build" "$T/src/rust_frontend/vf_mir_exporter/target"
}
run_branch Q rust-trait-impl-in-module 52e543da
run_branch S rust-trait-impl-prim-self f7a212b8
run_branch P rust-trait-impl-self-header f14fb940
step "done"
