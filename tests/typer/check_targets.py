#!/usr/bin/env python3
# Differential check of the elaborator's target models against clang.
#
# For each target, the elaborator folds a list of probe expressions (sizes,
# alignments, offsets, types of size_t, wchar_t...) and lays out a corpus of
# structs. The values are then checked with _Static_assert by clang for the
# corresponding triple, and bit-field offsets are compared with clang's
# record layout dump. Needs clang; run with `make check-targets`.
import re, subprocess, sys

COMMODE = sys.argv[1] if len(sys.argv) > 1 else "_build/default/bin/commode.exe"
TARGETS = {
    "x86_64-linux": "x86_64-linux-gnu",
    "i386-linux": "i386-linux-gnu",
    "aarch64-linux": "aarch64-linux-gnu",
    "arm-linux": "arm-linux-gnueabihf",
    "riscv64-linux": "riscv64-linux-gnu",
    "x86_64-windows": "x86_64-windows-msvc",
}

STRUCTS = """
struct s1 { char c; short s; };
struct s2 { char c; int i; };
struct s3 { char c; long l; };
struct s4 { char c; long long ll; };
struct s5 { char c; float f; };
struct s6 { char c; double d; };
struct s7 { char c; long double ld; };
struct s8 { char c; void *p; };
struct s9 { char c; _Bool b; };
struct s10 { char c; _Complex double z; };
struct s11 { char c; _Complex long double z; };
struct s12 { short a[3]; char c; };
struct s13 { char c; struct s7 inner; char d; };
union u1 { char c[5]; int i; double d; };
union u2 { char c; long long ll; };
struct b1 { char c; int : 4; };
struct b2 { char c; int : 0; char d; };
struct b3 { char a : 4; int b : 30; char d; };
struct b4 { char c; long long x : 3; };
struct b5 { short s; char c : 7; char d : 2; };
struct b6 { char c; unsigned long long x : 40; char d; };
struct b7 { char c[7]; long long x : 40; };
struct b8 { char c[3]; long long x : 33; };
struct b9 { int a : 31; long long b : 40; };
struct b10 { char c; long long x : 60; };
struct b11 { unsigned a : 3; unsigned b : 5; int c : 30; char d; unsigned : 0; unsigned e : 1; };
struct b12 { char a : 4; char b : 4; char c : 4; };
struct b13 { int a : 3; char b; int c : 5; short d : 9; };
struct b14 { long long l : 33; char c; };
struct b15 { char c; short : 0; int x : 3; };
struct b16 { _Bool a : 1; _Bool b : 1; int c : 1; };
struct b17 { char c; int : 0; int : 3; char d; };
union b18 { char a : 3; int b : 17; };
struct b19 { char a; long long : 0; char b; };
struct b20 { unsigned short a : 9; unsigned short b : 9; unsigned short c : 9; };
struct f1 { int n; double data[]; };
struct a1 { char c; _Alignas(16) int x; };
struct a2 { int kind; union { int i; float f; struct { short lo, hi; }; }; };
typedef __builtin_va_list va; struct v1 { char c; va v; };
"""

PROBES = [
    "sizeof(short)", "sizeof(int)", "sizeof(long)", "sizeof(long long)",
    "sizeof(void *)", "sizeof(float)", "sizeof(double)", "sizeof(long double)",
    "_Alignof(short)", "_Alignof(int)", "_Alignof(long)", "_Alignof(long long)",
    "_Alignof(void *)", "_Alignof(double)", "_Alignof(long double)",
    "sizeof(_Complex long double)", "_Alignof(_Complex double)",
    "sizeof(va)", "_Alignof(va)",
    "(char)-1 < 0",
    "_Generic(sizeof(int), unsigned int: 1, unsigned long: 2, unsigned long long: 3)",
    "_Generic((char *)0 - (char *)0, int: 1, long: 2, long long: 3)",
    "_Generic(L'a', int: 1, unsigned int: 2, unsigned short: 3, long: 4)",
    "_Generic(u'a', unsigned short: 1, unsigned int: 2)",
    "_Generic(U'a', unsigned int: 1, unsigned long: 2)",
    "_Generic(1L + 1U, long: 1, unsigned long: 2)",
    "_Generic(2147483648, long: 1, long long: 2)",
    "_Generic(4294967295, long: 1, long long: 2)",
    "_Generic(0xffffffffffff, long: 1, unsigned long: 2, long long: 3)",
    "sizeof(L\"ab\")", "sizeof(u\"\\U0001F600\")", "sizeof(L\"\\U0001F600\")",
    "L'\\xffff' == 0xffff",
    "(unsigned long)-1 == 4294967295",
]

def structs():
    return re.findall(r"^(struct|union) (\w+) \{", STRUCTS, re.M)

def offsets_probes():
    # offsetof of the non bit-field members of each struct
    probes = []
    for kind, name in structs():
        body = re.search(r"^%s %s \{(.*)\};" % (kind, name), STRUCTS, re.M).group(1)
        probes += ["sizeof(%s %s)" % (kind, name), "_Alignof(%s %s)" % (kind, name)]
        for decl in body.split(";"):
            decl = decl.strip()
            if not decl or ":" in decl or "{" in decl or "}" in decl:
                continue
            m = re.search(r"(\w+)(\[\d*\])?$", decl)
            if m:
                probes.append("(unsigned long)&((%s %s *)0)->%s" % (kind, name, m.group(1)))
    return probes

def elaborate_values(target, probes):
    src = STRUCTS + "".join("char probe_%d[(%s) + 1];\n" % (i, p) for i, p in enumerate(probes))
    out = subprocess.run([COMMODE, "elaborate", "-target", target], input=src, capture_output=True,
                         text=True)
    if out.returncode != 0:
        sys.exit("commode elaborate failed on %s:\n%s" % (target, out.stderr))
    values = {int(i): int(n) - 1 for i, n in re.findall(r"char probe_(\d+)\[(\d+)\];", out.stdout)}
    # bit-field offsets, in bits, per struct
    bits = {}
    current = None
    for line in out.stdout.splitlines():
        m = re.match(r"(struct|union) (\w+) \{ /\*", line)
        if m:
            current = m.group(2); bits[current] = {}
            continue
        m = re.match(r"\s+\S.* (\w+) : \d+; /\* offset (\d+), bit (\d+) \*/", line)
        if m and current:
            bits[current][m.group(1)] = int(m.group(2)) * 8 + int(m.group(3))
    return values, bits, src

def clang_bits(triple, src):
    src = src + "unsigned long force[] = {%s};\n" % ", ".join(
        "sizeof(%s %s)" % s for s in structs())
    out = subprocess.run(["clang", "-target", triple, "-fsyntax-only", "-w", "-x", "c", "-",
                          "-Xclang", "-fdump-record-layouts"],
                         input=src, capture_output=True, text=True)
    bits = {}
    current = None
    for line in out.stdout.splitlines():
        m = re.match(r"\s+0 \| (struct|union) (\w+)$", line)
        if m:
            current = m.group(2); bits[current] = {}
            continue
        m = re.match(r"\s+(\d+):(\d+)-\d+ \|   [^ ].* (\w+)$", line)
        if m and current:
            bits[current][m.group(3)] = int(m.group(1)) * 8 + int(m.group(2))
    return bits

failures = 0
for target, triple in TARGETS.items():
    probes = PROBES + offsets_probes()
    values, tbits, src = elaborate_values(target, probes)
    asserts = STRUCTS + "".join(
        "_Static_assert((%s) == %d, \"%d\");\n" % (p, values[i], i)
        for i, p in enumerate(probes))
    out = subprocess.run(["clang", "-target", triple, "-fsyntax-only", "-w", "-x", "c", "-"],
                         input=asserts, capture_output=True, text=True)
    errors = []
    for i in map(int, re.findall(r'static assertion failed.*?(\d+)$', out.stderr, re.M)):
        errors.append("  %s: elaborator says %d" % (probes[i], values[i]))
    if out.returncode != 0 and not errors:
        errors.append(out.stderr)
    cbits = clang_bits(triple, STRUCTS)
    for name, fields in tbits.items():
        for f, b in fields.items():
            c = cbits.get(name, {}).get(f)
            if c != b:
                errors.append("  bit-field %s.%s: elaborator bit %s, clang bit %s" % (name, f, b, c))
    print("%-16s %d checks, %s" % (target, len(probes) + sum(map(len, tbits.values())),
                                    "OK" if not errors else "%d FAILED" % len(errors)))
    for e in errors:
        print(e)
    failures += len(errors)
sys.exit(1 if failures else 0)
