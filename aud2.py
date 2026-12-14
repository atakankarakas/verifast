# Usage: python3 aud2.py LOG...  -- for each VeriFast -verbose 1 log, list the trait impl methods
# ('<Self as Trait>::f') that VeriFast verified, and which of them got a
# "Function prototype implementation check" (i.e. were checked against a declared prototype).
import re, sys, collections
for path in sys.argv[1:]:
    ver, proto = set(), set()
    for line in open(path, errors="replace"):
        line = line.rstrip("\n")
        m = re.search(r"Verifying function '(.*)'\s*$", line)
        if m: ver.add(m.group(1))
        m = re.search(r"Function '(.*)': Function prototype implementation check", line)
        if m: proto.add(m.group(1))
    impl = sorted(f for f in ver if " as " in f and ">::" in f)
    print(f"== {path}: verified {len(ver)}, trait-impl methods {len(impl)}, prototype checks {len(proto)}")
    unchecked = [f for f in impl if f not in proto]
    by = collections.Counter(re.sub(r".* as ([^<>]*(?:<[^>]*>)?)>::(\w+)$", r"\1::\2", f) for f in unchecked)
    print(f"   trait-impl methods WITHOUT a prototype check: {len(unchecked)}")
    for k, n in sorted(by.items()): print(f"     {n:3d}  {k}")
    hot = [f for f in unchecked if re.search(r"get_unchecked|GetDisjointMutIndex|SpecTrustedRandomAccess|ZipImpl|TrustedRandomAccess", f)]
    for f in hot: print("     !", f[:200])
