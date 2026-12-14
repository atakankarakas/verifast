#!/usr/bin/env bash
# r1088t: the #1088 follow-up fix on its own (wip/fix-1088-bind-erased-lifetimes 92040eb5 = c7230bdc + fix + test).
#   1. build it; run the new test fn_bound_erased_ref_lifetime.rs (expect 0 errors)
#   2. put back c7230bdc's verifast1.ml, rebuild; run the test (expect the placeholder-typeid own mismatch)
#   3. restore the fix, rebuild; Rust suite
# Waits for rlft.sh to reach its negative suites (same machine).
set -uo pipefail
G=/content/r1088t
mkdir -p "$G"
exec > >(tee -a "$G/run.log") 2>&1
step() { echo; echo "=== $(date +%T) $*"; }
export PATH="$HOME/.cargo/bin:$PATH"
W=/content/w840; TC=nightly-2026-09-25; VFDEPS="$W/vfdeps-adf88dc"
STOCK="$W/verifast-26.10"; [ -x "$STOCK/bin/verifast" ] || STOCK="$HOME/.verifast/toolchains/verifast-26.10"
SYSROOT="$(rustup run "$TC" rustc --print sysroot)"
while ! grep -a -q -E 'negative suite|=== [0-9:]+ done' /content/rlft.out 2>/dev/null; do sleep 30; done
T=/content/f1088b; U=/content/vf1088b
env_build() {
  export PATH="$W/vf_decoder/bin:$VFDEPS/bin:$HOME/.cargo/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib" LIBRARY_PATH="$VFDEPS/lib" \
         OCAMLLIB="$VFDEPS/lib/ocaml" OCAMLFIND_CONF="$VFDEPS/etc/findlib.conf" \
         CAPNP_INCLUDE="$VFDEPS/include" CAPNP_INC_DIR="$VFDEPS/include" CAPNP="$VFDEPS/bin/capnp" RUSTUP_TOOLCHAIN="$TC"
}
dune_build() { ( env_build; cd "$T/src" && dune build -j "$(nproc)" vfconsole/vfconsole.exe refinement_checker/main.exe ) > "$G/fb-$1.log" 2>&1 || { grep -a -B2 -A10 'Error' "$G/fb-$1.log" | head -40; return 1; }
  cp -f "$T/src/_build/default/vfconsole/vfconsole.exe" "$U/bin/verifast"; cp -f "$T/src/_build/default/refinement_checker/main.exe" "$U/bin/refinement-checker"; echo "build $1 OK"; }
runtest() { ( cd "$T/tests/rust/purely_unsafe" && PATH="$U/bin:$VFDEPS/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 300 verifast -ignore_unwind_paths fn_bound_erased_ref_lifetime.rs ) > "$G/t-$1.log" 2>&1
  echo "## $1: exit $?; $(grep -a -E 'error|errors found' "$G/t-$1.log" | cut -c1-300 | tail -2)"; }
step "clone and build wip/fix-1088-bind-erased-lifetimes"
rm -rf "$T"; git clone -q --depth 1 -b wip/fix-1088-bind-erased-lifetimes https://github.com/atakankarakas/verifast.git "$T"
git -C "$T" log --oneline -1 | cut -c1-100
( env_build; cd "$T/src/rust_frontend/vf_mir_exporter" && cargo +$TC build --release ) > "$G/fc.log" 2>&1 || { tail -30 "$G/fc.log"; echo "EXPORTER BUILD FAILED"; exit 1; }
rm -rf "$U"; mkdir -p "$U"; cp -a "$STOCK/bin" "$U/"; chmod -R u+w "$U/bin"; cp -a "$T/bin/rust/." "$U/bin/rust/"
cp -f "$T/src/rust_frontend/vf_mir_exporter/target/release/vf_mir_exporter" "$U/bin/vf-rust-mir-exporter"
dune_build fix || exit 1
runtest fix
step "without the fix (c7230bdc's verifast1.ml)"
git -C "$T" fetch -q --depth 2 https://github.com/atakankarakas/verifast.git c7230bdc8cc209fdba6c416a66fe6a66621f514c && git -C "$T" checkout -q c7230bdc8cc209fdba6c416a66fe6a66621f514c -- src/verifast1.ml && git -C "$T" status --short | head -3
dune_build nofix && runtest nofix
step "restore the fix; Rust suite"
git -C "$T" checkout -q HEAD -- src/verifast1.ml && dune_build fix2 && runtest fix2
( cd "$T/tests/rust" && PATH="$U/bin:$VFDEPS/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 75m "$U/bin/mysh" -cpus "$(nproc)" < testsuite.mysh ) > "$G/suite.log" 2>&1
echo "exit $?; PASS $(grep -c '^PASS' "$G/suite.log"); $(tail -n 1 "$G/suite.log")"
grep -a -E '^FAIL' "$G/suite.log" | cut -c1-200
step "done"
