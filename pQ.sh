#!/usr/bin/env bash
# Upstream candidate P2 (fork branch rust-trait-impl-prim-self f6faf954 = P + primitive self types): build, tests, suites.
# module probes, then VeriFast's full Rust and root C/Java suites.
set -uo pipefail
G=/content/g840; N=pQ
mkdir -p "$G/$N"
exec > >(tee -a "$G/$N.log") 2>&1
step() { echo; echo "=== $(date +%T) $*"; }
step "waiting for pP3"
while pgrep -f '/content/pP3[.]sh' >/dev/null; do sleep 15; done
W=/content/vfhw; STOCK="$W/verifast-26.10"; VFDEPS="$W/vfdeps-adf88dc"; TC=nightly-2026-09-25
export PATH="$W/vf_decoder/bin:$VFDEPS/bin:$HOME/.cargo/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib" LIBRARY_PATH="$VFDEPS/lib" \
       OCAMLLIB="$VFDEPS/lib/ocaml" OCAMLFIND_CONF="$VFDEPS/etc/findlib.conf" \
       CAPNP_INCLUDE="$VFDEPS/include" CAPNP_INC_DIR="$VFDEPS/include" CAPNP="$VFDEPS/bin/capnp" RUSTUP_TOOLCHAIN="$TC"
SYSROOT="$(rustup run "$TC" rustc --print sysroot)"; NPROC="$(nproc)"; MYSH="$STOCK/bin/mysh"
T=/content/vfQ; P=/content/vfQp
step "clone"
rm -rf "$T"; git clone -q --depth 4 -b rust-trait-impl-prim-self https://github.com/atakankarakas/verifast.git "$T"
h="$(git -C "$T" rev-parse --short=8 HEAD)"; echo "head $h"; [ "$h" = f6faf954 ] || { echo "UNEXPECTED HEAD"; exit 1; }
step "build"
( cd "$T/src/rust_frontend/vf_mir_exporter" && cargo +$TC build --release ) > "$G/$N/fc.log" 2>&1 || { tail -30 "$G/$N/fc.log"; exit 1; }
( cd "$T/src" && dune build -j "$NPROC" vfconsole/vfconsole.exe refinement_checker/main.exe ) > "$G/$N/fb.log" 2>&1 || { grep -v '^ *$' "$G/$N/fb.log" | tail -30; exit 1; }
rm -rf "$P"; mkdir -p "$P"; cp -a "$STOCK/bin" "$P/"; chmod -R u+w "$P/bin"
rm -rf "$P/bin/rust" && cp -a "$T/bin/rust" "$P/bin/rust"
cp -f "$T/src/_build/default/vfconsole/vfconsole.exe" "$P/bin/verifast"
cp -f "$T/src/_build/default/refinement_checker/main.exe" "$P/bin/refinement-checker"
cp -f "$T/src/rust_frontend/vf_mir_exporter/target/release/vf_mir_exporter" "$P/bin/vf-rust-mir-exporter"
echo "build OK"
step "tests"
cd "$T/tests/rust/purely_unsafe"
cp /content/prim/mod_impl_bad.rs /content/prim/prim_self_unsound2.rs .
for t in "traits_prim_self.rs" "traits_prim_self_error.rs" "-allow_should_fail traits_prim_self_error.rs" "prim_self_unsound2.rs" "traits_in_module.rs" "mod_impl_bad.rs" "-ignore_ref_creation traits_self_method.rs" "-allow_should_fail traits_self_method_error.rs"; do
  echo "--- $t"
  LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" "$P/bin/verifast" $t 2>&1 | grep -a -E 'error|errors found' | head -2 | cut -c1-200; echo "exit ${PIPESTATUS[0]}"
done
rm -f mod_impl_bad.rs prim_self_unsound2.rs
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
