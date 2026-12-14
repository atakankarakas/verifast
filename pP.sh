#!/usr/bin/env bash
# Upstream candidate P (fork branch rust-trait-impl-self-header 933c1cca, on M = c90c8181): build M alone and M + P,
# run the new tests (and a primitive-self-type probe) with both, then VeriFast's Rust and C/Java suites with M + P.
set -uo pipefail
G=/content/g840; N=pP
mkdir -p "$G/$N"
exec > >(tee -a "$G/$N.log") 2>&1
step() { echo; echo "=== $(date +%T) $*"; }
W=/content/vfhw; STOCK="$W/verifast-26.10"; VFDEPS="$W/vfdeps-adf88dc"; TC=nightly-2026-09-25
export PATH="$W/vf_decoder/bin:$VFDEPS/bin:$HOME/.cargo/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib" LIBRARY_PATH="$VFDEPS/lib" \
       OCAMLLIB="$VFDEPS/lib/ocaml" OCAMLFIND_CONF="$VFDEPS/etc/findlib.conf" \
       CAPNP_INCLUDE="$VFDEPS/include" CAPNP_INC_DIR="$VFDEPS/include" CAPNP="$VFDEPS/bin/capnp" RUSTUP_TOOLCHAIN="$TC"
SYSROOT="$(rustup run "$TC" rustc --print sysroot)"; NPROC="$(nproc)"; MYSH="$STOCK/bin/mysh"
T=/content/vfP
step "clone"
rm -rf "$T"; git clone -q --depth 2 -b rust-trait-impl-self-header https://github.com/atakankarakas/verifast.git "$T"
h="$(git -C "$T" rev-parse --short=8 HEAD)"; echo "head $h"; [ "$h" = "${EXPECT:-933c1cca}" ] || { echo "UNEXPECTED HEAD"; exit 1; }
step "build exporter"
( cd "$T/src/rust_frontend/vf_mir_exporter" && cargo +$TC build --release ) > "$G/$N/fc.log" 2>&1 || { tail -30 "$G/$N/fc.log"; exit 1; }
mk() { # $1 = output dir
  rm -rf "$1"; mkdir -p "$1"; cp -a "$STOCK/bin" "$1/"; chmod -R u+w "$1/bin"
  rm -rf "$1/bin/rust" && cp -a "$T/bin/rust" "$1/bin/rust"
  cp -f "$T/src/_build/default/vfconsole/vfconsole.exe" "$1/bin/verifast"
  cp -f "$T/src/_build/default/refinement_checker/main.exe" "$1/bin/refinement-checker"
  cp -f "$T/src/rust_frontend/vf_mir_exporter/target/release/vf_mir_exporter" "$1/bin/vf-rust-mir-exporter"
}
step "build M alone (verify_expr.ml from HEAD~1)"
git -C "$T" show HEAD~1:src/verify_expr.ml > "$G/$N/verify_expr.M.ml"; cp "$T/src/verify_expr.ml" "$G/$N/verify_expr.P.ml"
cp "$G/$N/verify_expr.M.ml" "$T/src/verify_expr.ml"
( cd "$T/src" && dune build -j "$NPROC" vfconsole/vfconsole.exe refinement_checker/main.exe ) > "$G/$N/fbM.log" 2>&1 || { grep -v '^ *$' "$G/$N/fbM.log" | tail -30; exit 1; }
mk /content/vfPm
step "build M + P"
cp "$G/$N/verify_expr.P.ml" "$T/src/verify_expr.ml"
( cd "$T/src" && dune build -j "$NPROC" vfconsole/vfconsole.exe refinement_checker/main.exe ) > "$G/$N/fbP.log" 2>&1 || { grep -v '^ *$' "$G/$N/fbP.log" | tail -30; exit 1; }
mk /content/vfPp
git -C "$T" status --short
cat > "$T/tests/rust/purely_unsafe/probe_prim_self.rs" <<'RS'
trait Digit {
    unsafe fn small_digit(&self) -> u8;
    //@ req true;
    //@ ens result < 10;
}

impl Digit for u8 {
    unsafe fn small_digit(&self) -> u8
    //@ req true;
    //@ ens result == 12;
    {
        12
    }
}

fn main() {}
RS
step "tests"
cd "$T/tests/rust/purely_unsafe"
for B in vfPm vfPp; do
  for t in "-ignore_ref_creation traits_self_method.rs" "traits_self_method_error.rs" "-allow_should_fail traits_self_method_error.rs" "probe_prim_self.rs" "traits0.rs" "-allow_should_fail -allow_dead_code traits0_error.rs"; do
    echo "--- $B: $t"
    LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" /content/$B/bin/verifast $t 2>&1 | grep -v '^ *$' | tail -4 | cut -c1-200; echo "exit ${PIPESTATUS[0]}"
  done
done
rm -f probe_prim_self.rs
[ "${SUITES:-1}" = 1 ] || { step "done (no suites)"; exit 0; }
step "tests/rust/testsuite.mysh with M + P"
( cd "$T/tests/rust" && PATH="/content/vfPp/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 60m "$MYSH" -cpus "$NPROC" < testsuite.mysh ) > "$G/$N/rust.log" 2>&1
echo "rust exit $?; PASS $(grep -c '^PASS' "$G/$N/rust.log"); $(tail -n 1 "$G/$N/rust.log")"
grep -a -E '^FAIL' "$G/$N/rust.log" | cut -c1-200
step "root testsuite.mysh (C/Java) with M + P"
( cd "$T" && PATH="/content/vfPp/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 75m "$MYSH" -cpus "$NPROC" < testsuite.mysh ) > "$G/$N/root.log" 2>&1
echo "root exit $?; PASS $(grep -c '^PASS' "$G/$N/root.log"); $(tail -n 1 "$G/$N/root.log")"
grep -a -E '^FAIL' "$G/$N/root.log" | cut -c1-200
step "done"
