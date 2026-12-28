#!/usr/bin/env python3
"""Build, calibrate, and benchmark GHC nofib programs with mhs, mhs -j, and ghc -O2.

All downloaded sources, packages, and compiled binaries live under
benchmarks/build/nofib/ (gitignored); timing results are written to
benchmarks/results/.

Usage:
    benchmarks/nofib.py setup                     # clone nofib & fetch mhs packages
    benchmarks/nofib.py build                     # compile with mhs and ghc -O2
    benchmarks/nofib.py calibrate                 # pick input sizes & check stdout
    benchmarks/nofib.py bench [-n 3]              # run interleaved timing rounds
    benchmarks/nofib.py all [-n 3]                # setup + build + calibrate + bench
    benchmarks/nofib.py summary [RESULTS.json]    # print summary from saved JSON
"""

import argparse
import concurrent.futures
import datetime
import json
import math
import os
import re
import shlex
import shutil
import statistics
import subprocess
import sys
import time

BENCH_DIR = os.path.dirname(os.path.abspath(__file__))
ROOT_DIR = os.path.dirname(BENCH_DIR)
BUILD_DIR = os.path.join(BENCH_DIR, "build", "nofib")
NOFIB_SRC = os.path.join(BUILD_DIR, "src")
COMMON = os.path.join(NOFIB_SRC, "nofib-common")
PKGDB = os.path.join(BUILD_DIR, "pkgdb")
BINDIR = os.path.join(BUILD_DIR, "bin")
GHC_OBJDIR = os.path.join(BUILD_DIR, "ghc-obj")
RESULTS_DIR = os.path.join(BENCH_DIR, "results")

MANIFEST = os.path.join(BUILD_DIR, "manifest.json")
CALIB = os.path.join(BUILD_DIR, "calibrated.json")
LATEST_RESULTS = os.path.join(RESULTS_DIR, "nofib-latest.json")

NOFIB_REPO = "https://gitlab.haskell.org/ghc/nofib.git"
DEFAULT_CATS = ["imaginary", "spectral", "real"]
MHS_PKGS = [
    "mhs:containers",
    "mhs:mtl",
    "mhs:random-mhs",
    "mhs:parsec",
    "mhs:time",
    "mhs:parallel",
]
# Programs where combinator sharing skips repeated work across iterations.
SHARING_OUTLIERS = {"spectral__atom", "real__mkhprog"}


def resolve_mhs(mhs_arg):
    if os.path.isabs(mhs_arg):
        return mhs_arg
    cand = os.path.join(ROOT_DIR, mhs_arg)
    if os.path.exists(cand):
        return cand
    found = shutil.which(mhs_arg)
    if found:
        return found
    return cand


def cmd_setup(args):
    mhs = resolve_mhs(args.mhs)
    os.makedirs(BUILD_DIR, exist_ok=True)
    if not os.path.isdir(NOFIB_SRC):
        print(f"Cloning {NOFIB_REPO} into {NOFIB_SRC} ...")
        subprocess.run(
            ["git", "clone", "--depth", "1", NOFIB_REPO, NOFIB_SRC],
            check=True,
        )
    else:
        print(f"nofib sources already present at {NOFIB_SRC}")

    os.makedirs(PKGDB, exist_ok=True)
    if not os.path.exists(mhs):
        sys.exit(f"mhs binary not found: {mhs}")
    for pkg in MHS_PKGS:
        print(f"Installing {pkg} into {PKGDB} ...")
        subprocess.run([mhs, "-a", f"-a{PKGDB}", "-Q", pkg], check=True)
    print("Setup complete.")


def discover(cats, filt=None):
    benches = []
    for cat in cats:
        root = os.path.join(NOFIB_SRC, cat)
        if not os.path.isdir(root):
            continue
        for name in sorted(os.listdir(root)):
            d = os.path.join(root, name)
            if not os.path.isdir(d):
                continue
            if os.path.exists(os.path.join(d, "Main.hs")) or os.path.exists(os.path.join(d, "Main.lhs")):
                items = [(cat, name, d)]
            else:
                items = []
                for sub in sorted(os.listdir(d)):
                    sd = os.path.join(d, sub)
                    if os.path.isdir(sd) and (
                        os.path.exists(os.path.join(sd, "Main.hs"))
                        or os.path.exists(os.path.join(sd, "Main.lhs"))
                    ):
                        items.append((cat, f"{name}/{sub}", sd))
            for item in items:
                label = f"{item[0]}/{item[1]}"
                if not filt or filt in label:
                    benches.append(item)
    return benches


def strip_rts(argv):
    out = []
    in_rts = False
    for a in argv:
        if a == "+RTS":
            in_rts = True
        elif a == "-RTS":
            in_rts = False
        elif not in_rts:
            out.append(a)
    return out


def parse_makefile(d):
    mk = os.path.join(d, "Makefile")
    opts = {"FAST": None, "NORM": None, "SLOW": None, "PROG": [], "STDIN": {}}
    if not os.path.exists(mk):
        return opts
    with open(mk, errors="ignore") as f:
        txt = f.read()
    txt = re.sub(r"\\\n\s*", " ", txt)

    def get_var(var):
        vals = []
        for m in re.finditer(rf"^\s*{var}\s*([+:]?=)\s*(.*)$", txt, re.M):
            op, val = m.group(1), m.group(2).split("#")[0].strip()
            if "$" in val:
                continue
            parts = shlex.split(val) if val else []
            if op == "+=":
                vals.extend(parts)
            else:
                vals = parts
        return vals

    for mode in ["FAST", "NORM", "SLOW"]:
        m = re.search(rf"^\s*{mode}_OPTS\s*[+:]?=\s*(.*)$", txt, re.M)
        if m:
            val = m.group(1).split("#")[0].strip()
            if "$" not in val:
                opts[mode] = strip_rts(shlex.split(val)) if val else []
    opts["PROG"] = strip_rts(get_var("PROG_ARGS"))

    m = re.search(r"^\s*STDIN_FILE\s*:?=\s*(\S+)", txt, re.M)
    if m and "$" not in m.group(1):
        p = os.path.join(d, m.group(1))
        if os.path.exists(p):
            opts["STDIN"]["DEFAULT"] = p

    base = os.path.basename(d)
    for mode, suf in [("FAST", ".faststdin"), ("NORM", ".stdin"), ("SLOW", ".slowstdin")]:
        p = os.path.join(d, base + suf)
        if os.path.exists(p):
            opts["STDIN"][mode] = p
    return opts


def get_mode_args_stdin(opts, mode):
    base_args = list(opts["PROG"])
    if opts[mode] is not None:
        args = base_args + opts[mode]
    elif mode == "NORM" and opts["FAST"] is not None:
        args = base_args + opts["FAST"]
    else:
        args = base_args
    stdin = (
        opts["STDIN"].get(mode)
        or opts["STDIN"].get("DEFAULT")
        or opts["STDIN"].get("NORM")
        or opts["STDIN"].get("FAST")
    )
    return args, stdin


def build_one(item, mhs, ghc):
    cat, name, d = item
    bid = f"{cat}__{name.replace('/', '__')}"
    mhs_bin = os.path.join(BINDIR, bid + ".mhs")
    ghc_bin = os.path.join(BINDIR, bid + ".ghc")
    objdir = os.path.join(GHC_OBJDIR, bid)
    os.makedirs(objdir, exist_ok=True)

    mhs_ok = False
    mhs_err = ""
    used_cpp = False
    for cpp in [False, True]:
        cmd = [mhs] + (["-XCPP"] if cpp else []) + [
            "-a", f"-a{PKGDB}", "-i", f"-i{d}", f"-i{COMMON}", f"-o{mhs_bin}", "Main"
        ]
        r = subprocess.run(cmd, cwd=d, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True, timeout=90)
        if r.returncode == 0 and os.path.exists(mhs_bin):
            mhs_ok = True
            used_cpp = cpp
            break
        if not cpp:
            mhs_err = " | ".join((r.stderr or r.stdout).strip().splitlines()[:2])[:140]

    if not mhs_ok:
        return {"cat": cat, "name": name, "dir": d, "id": bid, "mhs_ok": False, "ghc_ok": False, "mhs_err": mhs_err}

    ghc_ok = False
    ghc_err = ""
    for extra in ([["-cpp"]] if used_cpp else [[], ["-cpp"]]):
        cmd = [
            ghc, "-O2", "--make", "-w",
            f"-i{d}", f"-i{COMMON}",
            "-outputdir", objdir,
            "-o", ghc_bin,
        ] + extra + ["Main"]
        r = subprocess.run(cmd, cwd=d, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True, timeout=90)
        if r.returncode == 0 and os.path.exists(ghc_bin):
            ghc_ok = True
            break
        ghc_err = " | ".join((r.stderr or r.stdout).strip().splitlines()[:3])[:160]

    return {
        "cat": cat,
        "name": name,
        "dir": d,
        "id": bid,
        "mhs_bin": mhs_bin,
        "ghc_bin": ghc_bin,
        "mhs_ok": mhs_ok,
        "ghc_ok": ghc_ok,
        "mhs_err": mhs_err,
        "ghc_err": ghc_err,
        "opts": parse_makefile(d),
    }


def cmd_build(args):
    if not os.path.isdir(NOFIB_SRC) or not os.path.isdir(PKGDB):
        cmd_setup(args)
    mhs = resolve_mhs(args.mhs)
    os.makedirs(BINDIR, exist_ok=True)
    os.makedirs(GHC_OBJDIR, exist_ok=True)
    cats = [c.strip() for c in args.cats.split(",") if c.strip()]
    benches = discover(cats, args.filter)
    results = []
    with concurrent.futures.ThreadPoolExecutor(max_workers=args.jobs) as ex:
        futs = [ex.submit(build_one, b, mhs, args.ghc) for b in benches]
        for fut in futs:
            results.append(fut.result())
    with open(MANIFEST, "w") as f:
        json.dump(results, f, indent=2)

    both = [r for r in results if r["mhs_ok"] and r["ghc_ok"]]
    mhs_only = [r for r in results if r["mhs_ok"] and not r["ghc_ok"]]
    print(f"Discovered: {len(results)} | Both built: {len(both)} | mhs-only (GHC failed): {len(mhs_only)}")
    for cat in cats:
        c_both = [r for r in both if r["cat"] == cat]
        print(f"  {cat:10s}: {len(c_both)}")
    if mhs_only:
        print("\nBuilt by mhs but failed under GHC:")
        for r in mhs_only:
            print(f"  {r['cat']}/{r['name']}: {r['ghc_err']}")


def run_once(exe, rts_args, prog_args, cwd, stdin_path, timeout=15.0):
    cmd = [exe] + rts_args + prog_args
    fin = open(stdin_path, "rb") if stdin_path and os.path.exists(stdin_path) else subprocess.DEVNULL
    t0 = time.perf_counter()
    try:
        r = subprocess.run(cmd, cwd=cwd, stdin=fin, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout)
        dt = time.perf_counter() - t0
        return r.returncode, dt, r.stdout, r.stderr
    except subprocess.TimeoutExpired:
        return -999, timeout, b"", b"TIMEOUT"
    finally:
        if fin is not subprocess.DEVNULL:
            fin.close()


def cmd_calibrate(args):
    with open(MANIFEST) as f:
        data = json.load(f)
    both = [r for r in data if r["mhs_ok"] and r["ghc_ok"]]
    if args.filter:
        both = [r for r in both if args.filter in f"{r['cat']}/{r['name']}"]
    rts_mhs = ["+RTS", f"-H{args.heap}", "-RTS"]
    rts_jit = ["+RTS", f"-H{args.heap}", "-j", "-RTS"]

    selected = []
    skipped = []
    for r in both:
        label = f"{r['cat']}/{r['name']}"
        opts = r["opts"]

        modes_order = [m for m in ["FAST", "NORM", "SLOW"] if opts[m] is not None] or ["NORM"]
        chosen = None
        last_reason = "no suitable mode"

        for mode in modes_order:
            prog_args, stdin_p = get_mode_args_stdin(opts, mode)

            # Warm Gatekeeper / dyld cache on first launch of freshly built Mach-O binaries.
            rc_g, dt_g, out_g, err_g = run_once(r["ghc_bin"], [], prog_args, r["dir"], stdin_p, timeout=8.0)
            if rc_g != 0:
                last_reason = f"ghc {mode} failed (rc={rc_g}): {err_g.decode('utf-8', 'ignore').strip()[:80]}"
                continue
            if mode == modes_order[0] and dt_g > 0.05:
                rc_g, dt_g, out_g, err_g = run_once(r["ghc_bin"], [], prog_args, r["dir"], stdin_p, timeout=8.0)

            rc_m, dt_m, out_m, err_m = run_once(r["mhs_bin"], rts_mhs, prog_args, r["dir"], stdin_p, timeout=8.0)
            if rc_m == -999:
                if chosen:
                    break
                last_reason = f"mhs {mode} timed out (>8s)"
                continue
            if rc_m != 0:
                if chosen:
                    break
                last_reason = f"mhs {mode} failed (rc={rc_m}): {err_m.decode('utf-8', 'ignore').strip()[:80]}"
                continue

            if out_m != out_g:
                last_reason = f"{mode} stdout mismatch mhs ({len(out_m)}B) vs ghc ({len(out_g)}B)"
                chosen = None
                break

            rc_j, dt_j, out_j, err_j = run_once(r["mhs_bin"], rts_jit, prog_args, r["dir"], stdin_p, timeout=8.0)
            if rc_j != 0:
                last_reason = f"mhs -j {mode} failed (rc={rc_j}): {err_j.decode('utf-8', 'ignore').strip()[:80]}"
                chosen = None
                break
            if out_j != out_m:
                last_reason = f"JIT MISMATCH on {mode}: mhs ({len(out_m)}B) vs mhs -j ({len(out_j)}B)"
                chosen = None
                break

            if mode == modes_order[0] and dt_m < 1.0:
                _, dt_m, _, _ = run_once(r["mhs_bin"], rts_mhs, prog_args, r["dir"], stdin_p, timeout=8.0)

            chosen = (mode, prog_args, stdin_p, dt_m, dt_j, dt_g)
            if (dt_m >= 0.8 and dt_g >= 0.015) or dt_m >= 2.5:
                break

        if chosen:
            mode, prog_args, stdin_p, dt_m, dt_j, dt_g = chosen
            if dt_m < 0.02:
                skipped.append((label, f"too fast ({mode}: mhs={dt_m*1000:.1f}ms, ghc={dt_g*1000:.1f}ms)"))
                print(f"  SKIP {label:24s} (too fast: mhs={dt_m*1000:.1f}ms, ghc={dt_g*1000:.1f}ms)", flush=True)
            else:
                selected.append({
                    "cat": r["cat"],
                    "name": r["name"],
                    "dir": r["dir"],
                    "id": r["id"],
                    "mhs_bin": r["mhs_bin"],
                    "ghc_bin": r["ghc_bin"],
                    "mode": mode,
                    "args": prog_args,
                    "stdin": stdin_p,
                    "cal_mhs": dt_m,
                    "cal_jit": dt_j,
                    "cal_ghc": dt_g,
                })
                print(
                    f"  OK   {label:24s} [{mode:4s}]  mhs={dt_m:6.3f}s  jit={dt_j:6.3f}s"
                    f" ({dt_m/dt_j:5.2f}x)  ghc={dt_g:6.4f}s",
                    flush=True,
                )
        else:
            skipped.append((label, last_reason))
            print(f"  SKIP {label:24s} ({last_reason})", flush=True)

    with open(CALIB, "w") as f:
        json.dump({"selected": selected, "skipped": skipped}, f, indent=2)
    print(f"\nCalibrated: {len(selected)} selected, {len(skipped)} skipped")


def geomean(xs):
    return math.exp(sum(math.log(x) for x in xs) / len(xs))


def print_summary(rows, cats=None):
    if cats is None:
        cats = [c for c in DEFAULT_CATS if any(r["cat"] == c for r in rows)]
    for title, exclude in [
        ("CATEGORY SUMMARY — clean (excluding sharing outliers: atom, mkhprog)", SHARING_OUTLIERS),
        ("CATEGORY SUMMARY — all programs", set()),
    ]:
        print(f"\n=== {title} ===")
        print(f"{'Category':12s} {'N':>3s} {'JIT geomean':>12s} {'JIT range':>16s} {'mhs / ghc':>11s} {'jit / ghc':>11s}")
        for cat in cats + ["ALL"]:
            xs = [r for r in rows if (cat == "ALL" or r["cat"] == cat) and r["id"] not in exclude]
            if not xs:
                continue
            sp = [r["mhs"] / r["jit"] for r in xs]
            gm_jit = geomean(sp)
            gm_mg = geomean([r["mhs"] / r["ghc"] for r in xs])
            gm_jg = geomean([r["jit"] / r["ghc"] for r in xs])
            rng = f"{min(sp):.2f} - {max(sp):.2f}x"
            print(f"{cat:12s} {len(xs):3d} {gm_jit:11.2f}x {rng:>16s} {gm_mg:10.1f}x {gm_jg:10.1f}x")


def cmd_bench(args):
    with open(CALIB) as f:
        cal = json.load(f)
    selected = cal["selected"]
    if args.filter:
        selected = [b for b in selected if args.filter in f"{b['cat']}/{b['name']}"]
    rts_mhs = ["+RTS", f"-H{args.heap}", "-RTS"]
    rts_jit = ["+RTS", f"-H{args.heap}", "-j", "-RTS"]

    out = []
    for b in selected:
        label = f"{b['cat']}/{b['name']}"
        ts_m, ts_j, ts_g = [], [], []
        for _ in range(args.runs):
            rc_m, dt_m, _, _ = run_once(b["mhs_bin"], rts_mhs, b["args"], b["dir"], b["stdin"], timeout=30.0)
            rc_j, dt_j, _, _ = run_once(b["mhs_bin"], rts_jit, b["args"], b["dir"], b["stdin"], timeout=30.0)
            rc_g, dt_g, _, _ = run_once(b["ghc_bin"], [], b["args"], b["dir"], b["stdin"], timeout=30.0)
            assert rc_m == 0 and rc_j == 0 and rc_g == 0, f"{label} failed during bench"
            ts_m.append(dt_m)
            ts_j.append(dt_j)
            ts_g.append(dt_g)
        med_m = statistics.median(ts_m)
        med_j = statistics.median(ts_j)
        med_g = statistics.median(ts_g)
        rec = dict(b)
        rec.update({
            "mhs_runs": ts_m,
            "jit_runs": ts_j,
            "ghc_runs": ts_g,
            "mhs": med_m,
            "jit": med_j,
            "ghc": med_g,
        })
        out.append(rec)
        print(
            f"  {label:24s} [{b['mode']:4s}]  mhs={med_m:6.3f}s  jit={med_j:6.3f}s"
            f" ({med_m/med_j:5.2f}x)  ghc={med_g:6.4f}s  mhs/ghc={med_m/med_g:5.1f}x"
            f"  jit/ghc={med_j/med_g:5.1f}x",
            flush=True,
        )

    os.makedirs(RESULTS_DIR, exist_ok=True)
    ts = datetime.datetime.now().strftime("%Y%m%d-%H%M%S")
    out_path = args.out or os.path.join(RESULTS_DIR, f"nofib-{ts}.json")
    with open(out_path, "w") as f:
        json.dump(out, f, indent=2)
    with open(LATEST_RESULTS, "w") as f:
        json.dump(out, f, indent=2)
    print(f"\nWrote {out_path}")
    print_summary(out)


def cmd_summary(args):
    path = args.file or LATEST_RESULTS
    with open(path) as f:
        rows = json.load(f)
    print_summary(rows)


def cmd_all(args):
    cmd_setup(args)
    cmd_build(args)
    cmd_calibrate(args)
    cmd_bench(args)


def main():
    p = argparse.ArgumentParser(description="Benchmark GHC nofib programs with mhs, mhs -j, and ghc -O2.")
    p.add_argument("command", choices=["setup", "build", "calibrate", "bench", "summary", "all"])
    p.add_argument("file", nargs="?", help="JSON results file for 'summary' (default: benchmarks/results/nofib-latest.json)")
    p.add_argument("-m", "--mhs", default="bin/mhs", help="mhs binary (default: bin/mhs)")
    p.add_argument("-g", "--ghc", default="ghc", help="ghc binary (default: ghc)")
    p.add_argument("-n", "--runs", type=int, default=3, help="interleaved rounds per benchmark (default: 3)")
    p.add_argument("-H", "--heap", default="80M", help="mhs heap size (default: 80M)")
    p.add_argument("-j", "--jobs", type=int, default=6, help="parallel build jobs (default: 6)")
    p.add_argument("--cats", default=",".join(DEFAULT_CATS), help="comma-separated nofib categories")
    p.add_argument("--filter", default=None, help="substring filter on category/name")
    p.add_argument("-o", "--out", default=None, help="output JSON path for 'bench'")
    args = p.parse_args()

    {
        "setup": cmd_setup,
        "build": cmd_build,
        "calibrate": cmd_calibrate,
        "bench": cmd_bench,
        "summary": cmd_summary,
        "all": cmd_all,
    }[args.command](args)


if __name__ == "__main__":
    main()
