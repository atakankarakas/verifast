#!/usr/bin/env bash
# R rust-trait-impl-struct-args 5ac50536 (S2 + impls for structs with type arguments, e.g. `impl Digit for Pair<u8>`,
# are checked against the trait's spec): build, new tests and all probes (also on stock 26.10), then VeriFast's Rust
# suite and the root suite. On a fresh runtime: sets up stock 26.10, vfdeps and the decoder with #840's build.sh.
set -uo pipefail
G=/content/aud; N=pW
mkdir -p "$G/$N"
exec > >(tee -a "$G/$N.log") 2>&1
step() { echo; echo "=== $(date +%T) $*"; }
W=/content/w840
if [ ! -x "$W/verifast-26.10/bin/verifast" ]; then
  step "setup: #840 build.sh (stock 26.10, vfdeps, decoder, toolchain)"
  command -v rustup >/dev/null || curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh -s -- -y --profile minimal >/dev/null 2>&1
  export PATH="$HOME/.cargo/bin:$PATH"
  R=/content/r840; rm -rf "$R"; git init -q "$R"; git -C "$R" remote add origin https://github.com/atakankarakas/verify-rust-std.git
  git -C "$R" sparse-checkout set --cone verifast-proofs/core/slice/mod.rs/verifast-patches
  git -C "$R" fetch -q --depth 1 --filter=blob:none origin 00c211f11bcc099cdb6bbb470354e25a79168b89 && git -C "$R" checkout -q FETCH_HEAD || { echo "CHECKOUT FAILED"; exit 1; }
  ( cd "$R/verifast-proofs/core/slice/mod.rs" && VF_BUILD_WORK="$W" bash verifast-patches/build.sh /content/vf840 ) > "$G/$N/setup.log" 2>&1
  echo "build.sh exit $?"; tail -3 "$G/$N/setup.log"
  rm -rf "$W/verifast-src/src/_build"
fi
 STOCK="$W/verifast-26.10"; VFDEPS="$W/vfdeps-adf88dc"; TC=nightly-2026-09-25
export PATH="$W/vf_decoder/bin:$VFDEPS/bin:$HOME/.cargo/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib" LIBRARY_PATH="$VFDEPS/lib" \
       OCAMLLIB="$VFDEPS/lib/ocaml" OCAMLFIND_CONF="$VFDEPS/etc/findlib.conf" \
       CAPNP_INCLUDE="$VFDEPS/include" CAPNP_INC_DIR="$VFDEPS/include" CAPNP="$VFDEPS/bin/capnp" RUSTUP_TOOLCHAIN="$TC"
SYSROOT="$(rustup run "$TC" rustc --print sysroot)"; NPROC="$(nproc)"; MYSH="$STOCK/bin/mysh"
PROBES=/content/pW-probes
rm -rf "$PROBES"; mkdir -p "$PROBES"
for f in mod_self_bad.rs prim_mod_bad.rs prim_root_bad.rs safe_root.rs safe_mod.rs gen_root_ok.rs gen_root_bad.rs gen_mod_ok.rs gen_mod_bad.rs gen_self_ok.rs gen_self_bad.rs sargs_root_bad.rs sargs_mod_bad.rs sargs_self_bad.rs sargs_self_ok.rs; do
  curl -sfL "https://raw.githubusercontent.com/atakankarakas/verifast/9760eb182658aea8e1fcb59a22f59734e9ad9159/probes/$f" -o "$PROBES/$f" || { echo "probe $f missing"; exit 1; }
done
[ -x "$STOCK/bin/verifast" ] || STOCK="$HOME/.verifast/toolchains/verifast-26.10"; MYSH="$STOCK/bin/mysh"
sha256sum "$PROBES"/*.rs | cut -c1-12,65-
vf() { LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" "$1/bin/verifast" ${@:2} 2>&1 | grep -a -E 'error|errors found' | head -2 | sed 's/ (target: x86_64-unknown-linux-gnu (LP64))//' | cut -c1-200; echo "exit ${PIPESTATUS[0]}"; }
run_branch() {
  local name="$1" branch="$2" head="$3" root="$4"; shift 4
  local T="/content/vf$name" P="/content/vf${name}p"
  step "$name: clone $branch"
  rm -rf "$T"; git clone -q --depth 6 -b "$branch" https://github.com/atakankarakas/verifast.git "$T"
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
  step "$name: new tests"
  cd "$T/tests/rust/purely_unsafe"; local t
  for t in "$@"; do echo "--- $t"; vf "$P" $t; done
  step "$name: probes"
  cd "$PROBES"; for t in *.rs; do echo "--- $t"; vf "$P" "$t"; done
  step "$name: tests/rust/testsuite.mysh"
  ( cd "$T/tests/rust" && PATH="$P/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 60m "$MYSH" -cpus "$NPROC" < testsuite.mysh ) > "$G/$N/$name-rust.log" 2>&1
  echo "rust exit $?; PASS $(grep -c '^PASS' "$G/$N/$name-rust.log"); $(tail -n 1 "$G/$N/$name-rust.log")"
  grep -a -E '^FAIL' "$G/$N/$name-rust.log" | cut -c1-200
  if [ "$root" = root ]; then
    step "$name: root testsuite.mysh (C/Java)"
    ( cd "$T" && PATH="$P/bin:$PATH" LD_LIBRARY_PATH="$VFDEPS/lib:$SYSROOT/lib" timeout 75m "$MYSH" -cpus "$NPROC" < testsuite.mysh ) > "$G/$N/$name-root.log" 2>&1
    echo "root exit $?; PASS $(grep -c '^PASS' "$G/$N/$name-root.log"); $(tail -n 1 "$G/$N/$name-root.log")"
    grep -a -E '^FAIL' "$G/$N/$name-root.log" | cut -c1-200
  fi
  rm -rf "$T/src/_build" "$T/src/rust_frontend/vf_mir_exporter/target"
}
step "stock 26.10: sargs probes"
cd "$PROBES"; for f in sargs_*.rs; do echo "--- stock $f"; vf "$STOCK" "$f"; done
run_branch R rust-trait-impl-struct-args 5ac50536 root \
  "traits_struct_args.rs" "-allow_should_fail -allow_dead_code traits_struct_args_error.rs" \
  "traits_prim_self.rs" "-allow_should_fail -allow_dead_code traits_prim_self_error.rs" \
  "traits_in_module.rs" "-allow_should_fail -allow_dead_code traits_in_module_error.rs" "traits_generic_impl.rs" \
  "-ignore_ref_creation traits_self_method.rs" "-allow_should_fail -allow_dead_code traits_self_method_error.rs"
step "done"
