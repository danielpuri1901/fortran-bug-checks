#!/usr/bin/env python3
"""Build the original and a modern version, run the three checks, compare bits.

  run.py selftest        the clean modern version passes and a broken one is caught
  run.py measure I N     measure every N-th planted bug, starting at I
  run.py report          merge results/part-*.csv into results/
"""
import collections, csv, json, math, pathlib, re, shutil, struct, subprocess, sys, tempfile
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


# ---- the measurement ---------------------------------------------------------

KINDS = "wrong_type implicit_typing shared_memory save single_precision limit".split()
WITNESS = [("witness", str(p), "") for p in range(1, 201)]
WARN = ["-Wall", "-Wextra", "-Wconversion"]


def same_within(a, b, rtol=1e-6):
    """Two call logs agree if every real differs by at most rtol."""
    x, y = a.split(), b.split()
    if len(x) != len(y):
        return False
    for p, q in zip(x, y):
        if p == q:
            continue
        if p[:1] != b"r" or q[:1] != b"r":
            return False
        u, v = (struct.unpack(">d", bytes.fromhex(t[1:].decode()))[0] for t in (p, q))
        if not (math.isclose(u, v, rel_tol=rtol, abs_tol=0.0) or (math.isnan(u) and math.isnan(v))):
            return False
    return True


def how(want, got):
    """None if the process behaved like the original, else how it differed."""
    if got[:2] == want[:2]:
        return None
    if got[0] == "timeout":
        return "time"
    return "crash" if got[0] != want[0] else "bits"


def compare(build, jobs, want, tolerance=False):
    """Run the jobs until a difference settles the verdict. Returns
    (how the bits differ or "missed", same for rtol, job that showed it)."""
    bits = rtol = job_seen = None
    with ThreadPoolExecutor(4) as pool:
        for at in range(0, len(jobs), 4):
            chunk = jobs[at:at + 4]
            for job, w, g in zip(chunk, want[at:at + 4], pool.map(lambda j: run_one(build, j), chunk)):
                found = how(w, g)
                if found and not bits:
                    bits, job_seen = found, job[1]
                if tolerance and found and not rtol and (g[0] != w[0] or not same_within(w[1], g[1])):
                    rtol = found
            if bits and (rtol or not tolerance):
                break
    return bits or "missed", rtol or "missed", job_seen


def warnings_of(d, scratch):
    """gfortran warnings for the modern code, without line numbers."""
    out = subprocess.run(["gfortran", "-c", *F90, *WARN, *[str(d / f"{n}.f90") for n in MODERN]],
                         cwd=scratch, capture_output=True, text=True).stderr
    found = re.findall(r"^Warning: (.*)$", out, re.M)
    return collections.Counter(re.sub(r"at \(\d\)|line \d+", "", w) for w in found)


def first_error(d, scratch):
    out = subprocess.run(["gfortran", "-c", *F90, *[str(d / f"{n}.f90") for n in MODERN]],
                         cwd=scratch, capture_output=True, text=True).stderr
    found = re.search(r"^(?:Fatal )?Error: (.*)$", out, re.M)
    return re.sub(r" at \(\d\)", "", found[1]) if found else "link error"


def read_patch(path):
    text = path.read_text()
    head = dict(line.split(": ", 1) for line in text.split("\n---")[0].split("\n"))
    changed = [l for l in text.split("\n") if l[:1] in "+-" and not l.startswith(("+++", "---"))]
    target = re.search(r"^\+\+\+ b/(\S+)", text, re.M)[1]
    return head, target, " | ".join(" ".join(l.split()) for l in changed)[:160]


def measure(work, shard, shards):
    common = work / "common"
    build_common(common)
    sh(["gfortran", "-c", *BASE, ROOT / "tools/witness.f90"], common)
    original = work / "original"
    build_original(common, original)

    def link_witness(build):
        sh(["gfortran", common / "witness.o", common / "shim.o",
            *[build / f"{n}.o" for n in (MODERN if build != original else TARGETS)],
            common / "libslatec.a", "-o", build / "witness"], build)

    link_witness(original)
    with ThreadPoolExecutor(4) as pool:
        want = {name: list(pool.map(lambda j: run_one(original, j), jobs))
                for name, jobs in [*CHECKS.items(), *PRINTED.items(), ("witness", WITNESS)]}
    assert all(r[0] == 0 and r[1] for name in (*CHECKS, "witness") for r in want[name])
    (work / "warn").mkdir()
    clean_warnings = warnings_of(ROOT / "modern", work / "warn")

    rows = []
    for patch in sorted((ROOT / "bugs").glob("*.patch"))[shard::shards]:
        head, target, changed = read_patch(patch)
        row = dict(id=patch.name[:3], kind=head["kind"], routine=head["routine"],
                   change=head["change"], file=target, lines=changed)
        rows.append(row)
        d = work / patch.stem
        shutil.copytree(ROOT / "modern", d)
        sh(["patch", "-s", "-p1", "-i", patch], d)
        try:
            build_modern(common, d)
            link_witness(d)
        except subprocess.CalledProcessError:
            row["witness"] = "does not compile"
            row["error"] = first_error(d, work / "warn")
            continue
        row["warns"] = int(bool(warnings_of(d, work / "warn") - clean_warnings))
        for name, jobs in CHECKS.items():
            row[name], rtol, _ = compare(d, jobs, want[name], tolerance=name == "random")
            if name == "random":
                row["random_rtol"] = rtol
        for name, jobs in PRINTED.items():
            results = [run_one(d, j) for j in jobs]
            row[name] = "missed" if all((r[0], r[2]) == (w[0], w[2]) for r, w in zip(results, want[name])) else "caught"
        found, _, seed = compare(d, WITNESS, want["witness"])
        caught = any(row[c] != "missed" for c in CHECKS)
        row["witness"] = "search" if found != "missed" else "check only" if caught else "no difference found"
        row["witness_seed"] = seed or ""
        shutil.rmtree(d)
        print(row["id"], row["kind"], row["witness"], *[row[c] for c in CHECKS], flush=True)

    (ROOT / "results").mkdir(exist_ok=True)
    with open(ROOT / "results" / f"part-{shard:02}.csv", "w", newline="") as f:
        out = csv.DictWriter(f, COLUMNS, lineterminator="\n")
        out.writeheader()
        out.writerows(rows)


COLUMNS = ("id kind routine change file lines witness witness_seed random boundary programs "
           "printed1 printed3 random_rtol warns error").split()


def report():
    results = ROOT / "results"
    rows = []
    for part in sorted(results.glob("part-*.csv")):
        rows += list(csv.DictReader(part.open(newline="")))
        part.unlink()
    rows.sort(key=lambda r: r["id"])
    assert len(rows) == len(list((ROOT / "bugs").glob("*.patch"))), "a shard is missing"
    with open(results / "bugs.csv", "w", newline="") as f:
        out = csv.DictWriter(f, COLUMNS, lineterminator="\n")
        out.writeheader()
        out.writerows(rows)

    measures = [*CHECKS, "printed1", "printed3", "random_rtol"]
    real = [r for r in rows if r["witness"] in ("search", "check only")]
    escaped = lambda group, m: sum(r[m] == "missed" for r in group)
    summary = {
        "planted": len(rows),
        "witness": dict(collections.Counter(r["witness"] for r in rows)),
        "with_witness": len(real),
        "escaped": {m: escaped(real, m) for m in measures},
        "share_escaped": {m: round(escaped(real, m) / len(real), 4) for m in measures},
        "by_kind": {},
        "only_one_check_catches": {c: [r["id"] for r in real if r[c] != "missed"
                                       and all(r[o] == "missed" for o in CHECKS if o != c)] for c in CHECKS},
        "no_check_catches": [r["id"] for r in real if all(r[c] == "missed" for c in CHECKS)],
        "random_misses": [r["id"] for r in real if r["random"] == "missed"],
        "gfortran_warns": sum(r["warns"] == "1" for r in real),
        "caught_how": {c: dict(collections.Counter(r[c] for r in real)) for c in CHECKS},
    }
    for kind in KINDS:
        group = [r for r in rows if r["kind"] == kind]
        counted = [r for r in group if r in real]
        summary["by_kind"][kind] = {
            "planted": len(group),
            "does_not_compile": sum(r["witness"] == "does not compile" for r in group),
            "no_difference_found": sum(r["witness"] == "no difference found" for r in group),
            "with_witness": len(counted),
            "escaped": {m: escaped(counted, m) for m in measures},
        }
    with_bugs = [k for k in summary["by_kind"].values() if k["with_witness"]]
    summary["mean_share_over_kinds"] = {
        m: round(sum(k["escaped"][m] / k["with_witness"] for k in with_bugs) / len(with_bugs), 4) for m in measures}
    with open(ROOT / "random_misses.csv", newline="") as f:
        explained = [r["id"] for r in csv.DictReader(f)]
    assert explained == summary["random_misses"], "random_misses.csv must explain exactly these bugs"
    (results / "summary.json").write_text(json.dumps(summary, indent=1) + "\n")
    print(json.dumps(summary, indent=1))


if __name__ == "__main__":
    if sys.argv[1] == "report":
        report()
    else:
        with tempfile.TemporaryDirectory() as tmp:
            if sys.argv[1] == "selftest":
                selftest(pathlib.Path(tmp))
            else:
                measure(pathlib.Path(tmp), int(sys.argv[2]), int(sys.argv[3]))
