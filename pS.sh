#!/usr/bin/env bash
# Exact fork heads: Q rust-trait-impl-in-module 7e85ab1a (on master 0a83dba4) and P2 rust-trait-impl-prim-self a076ce27
# (on P f14fb940, on #1109 c90c8181): build, new tests and probes, then VeriFast's Rust and root C/Java suites.
set -uo pipefail
G=/content/g840; N=pS
mkdir -p "$G/$N"
exec > >(tee -a "$G/$N.log") 2>&1
step() { echo; echo "=== $(date +%T) $*"; }
step "waiting for pR"
while pgrep -f '/content/pR[.]sh' >/dev/null; do sleep 15; done
W=/content/vfhw; STOCK="$W/verifast-26.10"; VFDEPS="$W/vfdeps-adf88dc"; TC=nightly-2026-09-25
export PATH="$W/vf_decoder/bin:$VFDEPS/bin:$HOME/.cargo/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib" LIBRARY_PATH="$VFDEPS/lib" \
       OCAMLLIB="$VFDEPS/lib/ocaml" OCAMLFIND_CONF="$VFDEPS/etc/findlib.conf" \
       CAPNP_INCLUDE="$VFDEPS/include" CAPNP_INC_DIR="$VFDEPS/include" CAPNP="$VFDEPS/bin/capnp" RUSTUP_TOOLCHAIN="$TC"
SYSROOT="$(rustup run "$TC" rustc --print sysroot)"; NPROC="$(nproc)"; MYSH="$STOCK/bin/mysh"
run_branch() {
  local name="$1" branch="$2" head="$3"; shift 3
  local T="/content/vf$name" P="/content/vf${name}p"
  step "$name: clone $branch"
  rm -rf "$T"; git clone -q --depth 5 -b "$branch" https://github.com/atakankarakas/verifast.git "$T"
  local h; h="$(git -C "$T" rev-parse --short=8 HEAD)"; echo "head $h"; [ "$h" = "$head" ] || { echo "UNEXPECTED HEAD"; return 1; }
  step "$name: build"
  ( cd "$T/src/rust_frontend/vf_mir_exporter" && cargo +$TC build --release ) > "$G/$N/$name-fc.log" 2>&1 || { tail -30 "$G/$N/$name-fc.log"; return 1; }
  ( cd "$T/src" && dune build -j "$NPROC" vfconsole/vfconsole.exe refinement_checker/main.exe ) > "$G/$N/$name-fb.log" 2>&1 || { grep -v '^ *$' "$G/$N/$name-fb.log" | tail -30; return 1; }
  rm -rf "$P"; mkdir -p "$P"; cp -a "$STOCK/bin" "$P/"; chmod -R u+w "$P/bin"
  rm -rf "$P/bin/rust" && cp -a "$T/bin/rust" "$P/bin/rust"
  cp -f "$T/src/_build/default/vfconsole/vfconsole.exe" "$P/bin/verifast"
  cp -f "$T/src/_build/default/refinement_checker/main.exe" "$P/bin/refinement-checker"
  cp -f "$T/src/rust_frontend/vf_mir_exporter/target/release/vf_mir_exporter" "$P/bin/vf-rust-mir-exporter"
  echo "build OK"
  step "$name: tests"
  cd "$T/tests/rust/purely_unsafe"
  cp /content/prim/mod_impl.rs /content/prim/mod_impl_bad.rs /content/prim/mod_static.rs /content/prim/prim_self_unsound2.rs .
  local t
  for t in "$@"; do
    echo "--- $t"
    LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" "$P/bin/verifast" $t 2>&1 | grep -a -E 'error|errors found' | head -2 | cut -c1-200; echo "exit ${PIPESTATUS[0]}"
  done
  rm -f mod_impl.rs mod_impl_bad.rs mod_static.rs prim_self_unsound2.rs
  step "$name: tests/rust/testsuite.mysh"
  ( cd "$T/tests/rust" && PATH="$P/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 60m "$MYSH" -cpus "$NPROC" < testsuite.mysh ) > "$G/$N/$name-rust.log" 2>&1
  echo "rust exit $?; PASS $(grep -c '^PASS' "$G/$N/$name-rust.log"); $(tail -n 1 "$G/$N/$name-rust.log")"
  grep -a -E '^FAIL' "$G/$N/$name-rust.log" | cut -c1-200
  step "$name: root testsuite.mysh (C/Java)"
  ( cd "$T" && PATH="$P/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 75m "$MYSH" -cpus "$NPROC" < testsuite.mysh ) > "$G/$N/$name-root.log" 2>&1
  echo "root exit $?; PASS $(grep -c '^PASS' "$G/$N/$name-root.log"); $(tail -n 1 "$G/$N/$name-root.log")"
  grep -a -E '^FAIL' "$G/$N/$name-root.log" | cut -c1-200
  rm -rf "$T/src/_build" "$T/src/rust_frontend/vf_mir_exporter/target"
}
run_branch Q rust-trait-impl-in-module 7e85ab1a \
  "traits_in_module.rs" "traits_in_module_error.rs" "-allow_should_fail -allow_dead_code traits_in_module_error.rs" \
  "mod_static.rs" "mod_impl.rs"
run_branch S rust-trait-impl-prim-self a076ce27 \
  "traits_prim_self.rs" "traits_prim_self_error.rs" "-allow_should_fail -allow_dead_code traits_prim_self_error.rs" \
  "prim_self_unsound2.rs" "-ignore_ref_creation traits_self_method.rs" "traits_self_method_error.rs" \
  "-allow_should_fail -allow_dead_code traits_self_method_error.rs" "mod_impl.rs"
step "done"
