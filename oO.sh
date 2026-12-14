#!/usr/bin/env bash
# Upstream candidate O (fork branch rust-bool-bitwise-ops 528cdf66, on verifast master): the new test fails on stock
# 26.10 and passes when built from the branch; then VeriFast's full Rust and root C/Java suites with that build.
# Waits for g11 so the two do not share the two CPUs.
set -uo pipefail
G=/content/g840; N=oO
mkdir -p "$G/$N"
exec > >(tee -a "$G/$N.log") 2>&1
step() { echo; echo "=== $(date +%T) $*"; }
step "waiting for g11"
while pgrep -f '/content/g11[.]sh' >/dev/null; do sleep 20; done
W=/content/vfhw; STOCK="$W/verifast-26.10"; VFDEPS="$W/vfdeps-adf88dc"; TC=nightly-2026-09-25
export PATH="$W/vf_decoder/bin:$VFDEPS/bin:$HOME/.cargo/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib" LIBRARY_PATH="$VFDEPS/lib" \
       OCAMLLIB="$VFDEPS/lib/ocaml" OCAMLFIND_CONF="$VFDEPS/etc/findlib.conf" \
       CAPNP_INCLUDE="$VFDEPS/include" CAPNP_INC_DIR="$VFDEPS/include" CAPNP="$VFDEPS/bin/capnp" RUSTUP_TOOLCHAIN="$TC"
SYSROOT="$(rustup run "$TC" rustc --print sysroot)"; NPROC="$(nproc)"; MYSH="$STOCK/bin/mysh"
T=/content/vfO; P=/content/vfOp
step "clone"
rm -rf "$T"; git clone -q --depth 1 -b rust-bool-bitwise-ops https://github.com/atakankarakas/verifast.git "$T"
h="$(git -C "$T" rev-parse --short=8 HEAD)"; echo "head $h"; [ "$h" = 528cdf66 ] || { echo "UNEXPECTED HEAD"; exit 1; }
step "build"
( cd "$T/src/rust_frontend/vf_mir_exporter" && cargo +$TC build --release ) > "$G/$N/fc.log" 2>&1 || { tail -30 "$G/$N/fc.log"; exit 1; }
( cd "$T/src" && dune build -j "$NPROC" vfconsole/vfconsole.exe refinement_checker/main.exe ) > "$G/$N/fb.log" 2>&1 || { grep -v '^ *$' "$G/$N/fb.log" | tail -40; exit 1; }
rm -rf "$P"; mkdir -p "$P"; cp -a "$STOCK/bin" "$P/"; chmod -R u+w "$P/bin"
rm -rf "$P/bin/rust" && cp -a "$T/bin/rust" "$P/bin/rust"
cp -f "$T/src/_build/default/vfconsole/vfconsole.exe" "$P/bin/verifast"
cp -f "$T/src/_build/default/refinement_checker/main.exe" "$P/bin/refinement-checker"
cp -f "$T/src/rust_frontend/vf_mir_exporter/target/release/vf_mir_exporter" "$P/bin/vf-rust-mir-exporter"
echo "build OK"
step "new test: stock 26.10, then this branch"
cd "$T/tests/rust/purely_unsafe"
LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" "$STOCK/bin/verifast" bool_bitwise_ops.rs 2>&1 | tail -3 | cut -c1-240; echo "stock exit ${PIPESTATUS[0]}"
LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" "$P/bin/verifast" bool_bitwise_ops.rs 2>&1 | tail -3 | cut -c1-240; echo "branch exit ${PIPESTATUS[0]}"
step "tests/rust/testsuite.mysh"
( cd "$T/tests/rust" && PATH="$P/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 60m "$MYSH" -cpus "$NPROC" < testsuite.mysh ) > "$G/$N/rust.log" 2>&1
echo "rust exit $?; PASS $(grep -c '^PASS' "$G/$N/rust.log"); $(tail -n 1 "$G/$N/rust.log")"
grep -a -E '^FAIL' "$G/$N/rust.log" | cut -c1-200
step "root testsuite.mysh (C/Java)"
( cd "$T" && PATH="$P/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 75m "$MYSH" -cpus "$NPROC" < testsuite.mysh ) > "$G/$N/root.log" 2>&1
echo "root exit $?; PASS $(grep -c '^PASS' "$G/$N/root.log"); $(tail -n 1 "$G/$N/root.log")"
grep -a -E '^FAIL' "$G/$N/root.log" | cut -c1-200
rm -rf "$T/src/_build" "$T/src/rust_frontend/vf_mir_exporter/target"
step "done"
