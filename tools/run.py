#!/usr/bin/env python3
"""Build the original and a modern version, run the three checks, compare bits.

  run.py selftest   the clean modern version passes and a broken one is caught
"""
import pathlib, re, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor

ROOT = pathlib.Path(__file__).resolve().parent.parent
TARGETS = "dxset dxadd dxadj dxred dxc210 dxcon dbspvn dintrv dgamln j4save".split()
MODERN = "extended_range bsplines log_gamma error_state f77_adapters".split()
# Fixed flags. -finit-* fills locals with a fixed pattern, so a lost value gives
# the same wrong result on every run.
BASE = ["-O1", "-ffp-contract=off"]
FILL = ["-finit-integer=-858993460", "-finit-real=snan", "-finit-logical=true"]
F77 = BASE + ["-std=legacy", "-w"]
F90 = BASE + ["-std=f2008"]
CHECKS = {  # name -> list of (program, argument, stdin)
    "random": [("random", str(b), "") for b in range(1, 101)],
    "boundary": [("boundary", str(c), "") for c in range(1, 18)],
    "programs": [(p, "", "1\n") for p in ("test10", "test12", "test31")],
}
# A second measurement, not one of the three checks: only what each quick-check
# program prints and its exit code, as a user sees it. The number on stdin is the
# print level KPRINT: 1 is quiet, 3 prints the most.
PRINTED = {f"printed{k}": [(p, "", f"{k}\n") for p in ("test10", "test12", "test31")] for k in (1, 3)}


def sh(cmd, cwd, quiet=False):
    subprocess.run([str(c) for c in cmd], cwd=cwd, check=True, stdout=subprocess.DEVNULL if quiet else None)


def fc(flags, sources, cwd):
    sh(["gfortran", "-c", *flags, *sources], cwd)
    return [cwd / (s.stem + ".o") for s in sources]


def build_common(d):
    """Parts that never change: SLATEC support and quick checks, shim, drivers."""
    d.mkdir()
    support = sorted((ROOT / "third_party/slatec/src").glob("*.f")) + sorted(
        (ROOT / "third_party/slatec/chk").glob("*.f"))
    mains = [s for s in support if s.stem.startswith("test")]
    lib = fc(F77, [s for s in support if s not in mains], d)
    lib += fc(F90, [ROOT / "support/machine.f90"], d)
    sh(["ar", "rcs", "libslatec.a", *lib], d)
    fc(F77, mains, d)
    fc(BASE, [ROOT / "checks" / f"{n}.f90" for n in ("shim", "random", "boundary")], d)


def link(common, impl, out, extra=()):
    for prog in ("random", "boundary", "test10", "test12", "test31"):
        sh(["gfortran", *extra, common / f"{prog}.o", common / "shim.o", *impl,
            common / "libslatec.a", "-o", out / prog], out)


def build_original(common, d, extra=()):
    d.mkdir()
    objs = fc(F77 + FILL + list(extra), [ROOT / "original" / f"{n}.f" for n in TARGETS], d)
    # the shim owns the plain names, so the originals get an impl_ prefix
    renames = [a for n in TARGETS for a in ("--redefine-sym", f"{n}_=impl_{n}_")]
    for o in objs:
        sh(["objcopy", *renames, o], d)
    link(common, objs, d, extra)


def build_modern(common, d):
    """d holds a copy of modern/; a planted bug is applied to that copy."""
    link(common, fc(F90 + FILL, [d / f"{n}.f90" for n in MODERN], d), d)


def run_one(build, job):
    prog, arg, stdin = job
    with tempfile.TemporaryDirectory() as tmp:
        try:
            p = subprocess.run([build / prog, *([arg] if arg else [])], cwd=tmp, input=stdin.encode(),
                               stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, timeout=20)
            status, printed = p.returncode, p.stdout
        except subprocess.TimeoutExpired:
            status, printed = "timeout", b""
        log = pathlib.Path(tmp, "fort.77")
        # a runaway loop can write a huge log; the first 50 MB is enough to differ
        return status, log.open("rb").read(50_000_000) if log.exists() else b"", printed


def run_check(build, check):
    """One (exit status, call log) per process: what a check compares."""
    with ThreadPoolExecutor(4) as pool:
        return [r[:2] for r in pool.map(lambda j: run_one(build, j), CHECKS[check])]


def run_printed(build, name):
    return [(status, printed) for status, _, printed in (run_one(build, j) for j in PRINTED[name])]


def count_calls(common, d):
    """How often each check enters each routine, internal calls included (gcov)."""
    build_original(common, d, ["--coverage"])
    counts = {}
    for check in CHECKS:
        for f in d.glob("*.gcda"):
            f.unlink()
        run_check(d, check)
        counts[check] = dict.fromkeys(TARGETS, 0)
        for t in TARGETS:
            sh(["gcov", "-b", ROOT / "original" / f"{t}.f", "-o", d], d, quiet=True)
            found = re.search(rf"^function {t}_ called (\d+)", (d / f"{t}.f.gcov").read_text(), re.M)
            counts[check][t] = int(found.group(1)) if found else 0
    return counts


def show_first_difference(check, want, got):
    for job, a, b in zip(CHECKS[check], want, got):
        if a != b:
            x, y = a[1].split(b"\n"), b[1].split(b"\n")
            n = next((i for i, (p, q) in enumerate(zip(x, y)) if p != q), min(len(x), len(y)))
            print("  first difference", job[:2], "exit", a[0], b[0], "line", n, x[n:n + 1], y[n:n + 1])
            return


def selftest(work):
    common = work / "common"
    build_common(common)
    build_original(common, work / "original")
    want = {c: run_check(work / "original", c) for c in CHECKS}
    failed = False
    wanted_print = {n: run_printed(work / "original", n) for n in PRINTED}
    print("calls per routine  " + " ".join(f"{t:>8}" for t in TARGETS))
    for check, counts in count_calls(common, work / "coverage").items():
        print(f"{check:18} " + " ".join(f"{counts[t]:8}" for t in TARGETS))
        failed |= 0 in counts.values()  # every check must reach all ten routines
    for name, results in wanted_print.items():
        for job, (status, printed) in zip(PRINTED[name], results):
            print(f"original {name} {job[0]}: exit {status}, {len(printed)} bytes printed")
    for check, results in want.items():
        for job, (status, log) in zip(CHECKS[check], results):
            if status != 0 or not log:
                print("original ends abnormally:", job[:2], status, len(log))
                failed = True
    sabotage = ("ileft = ilo\n  end subroutine", "ileft = ilo + 1\n  end subroutine")
    for name, change in (("clean", None), ("broken", sabotage)):
        d = work / name
        shutil.copytree(ROOT / "modern", d)
        if change:
            text = (d / "bsplines.f90").read_text()
            assert change[0] in text
            (d / "bsplines.f90").write_text(text.replace(*change))
        build_modern(common, d)
        for check in CHECKS:
            got = run_check(d, check)
            same = got == want[check]
            ok = same if name == "clean" else not same
            failed |= not ok
            lines = sum(log.count(b"\n") for _, log in got)
            print(f"{name:7} {check:9} calls {lines:9}  same as original: {same!s:5}  {'ok' if ok else 'FAIL'}")
            if name == "clean" and not same:
                show_first_difference(check, want[check], got)
        for printed, wanted in wanted_print.items():
            same = run_printed(d, printed) == wanted
            failed |= name == "clean" and not same
            print(f"{name:7} {printed:9} same as original: {same}")
    sys.exit(1 if failed else 0)


if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as tmp:
        {"selftest": selftest}[sys.argv[1]](pathlib.Path(tmp))
