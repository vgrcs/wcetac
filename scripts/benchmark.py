#!/usr/bin/env python3
"""Run isolated supplier/consumer processes and retain reproducibility evidence."""
import argparse
import concurrent.futures
import datetime
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import signal
import subprocess
import threading
import time

ROOT = Path(__file__).resolve().parents[1]
STOP = threading.Event()
ACTIVE = set()
ACTIVE_LOCK = threading.Lock()


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def command_output(args):
    result = subprocess.run(args, cwd=ROOT, capture_output=True, text=True)
    return result.stdout.strip() if result.returncode == 0 else None


def run_process(command, directory, log, timeout):
    started = time.monotonic()
    with log.open("w") as stream:
        with ACTIVE_LOCK:
            if STOP.is_set():
                raise concurrent.futures.CancelledError()
            process = subprocess.Popen(command, cwd=directory, stdout=stream,
                                       stderr=subprocess.STDOUT, start_new_session=True)
            ACTIVE.add(process)
        timed_out = False
        try:
            code = process.wait(timeout=timeout)
        except subprocess.TimeoutExpired:
            timed_out = True
            kill_process(process)
            code = process.wait()
        finally:
            with ACTIVE_LOCK:
                ACTIVE.discard(process)
    return {"command": command, "returncode": code, "timeout": timed_out,
            "wall_seconds": time.monotonic() - started, "log": str(log)}


def kill_process(process):
    try:
        os.killpg(process.pid, signal.SIGKILL)
    except ProcessLookupError:
        pass


def run_case(args, name, arbiter, reduction, published):
    directory = args.output / f"{name}-{arbiter}-{reduction}"
    directory.mkdir()
    certificate = directory / "certificate.bin"
    common = [str(args.binary), name, "--datadir=" + str(ROOT / "data"), "--verbose"]
    if arbiter == "tdm":
        common.append("--tdm")
    if reduction == "original":
        common.append("--noreduce")
    common += ["+RTS", f"-M{args.heap_mb}m", "-RTS"]
    supplier = run_process(common + ["--certificate", str(certificate)],
                           directory, directory / "supplier.log", args.timeout)
    result = {"benchmark": name, "arbiter": arbiter, "reduction": reduction,
              "source_sha256": digest(ROOT / "data" / f"{name}.s"),
              "supplier": supplier, "status": "supplier_failed"}
    output = (directory / "supplier.log").read_text(errors="replace")
    match = re.search(r"^WCET=\s*(\S+)", output, re.MULTILINE)
    if match:
        result["wcet"] = float(match.group(1))
    if name in published:
        result["published_table6_wcet"] = published[name][arbiter]
        if "wcet" in result:
            result["difference_from_table6"] = result["wcet"] - published[name][arbiter]
    if supplier["returncode"] == 0 and certificate.exists():
        result["certificate_bytes"] = certificate.stat().st_size
        result["certificate_sha256"] = digest(certificate)
        consumer = run_process(common + ["--verify", str(certificate)],
                               directory, directory / "consumer.log", args.timeout)
        result["consumer"] = consumer
        accepted = "CERTIFICATE VALIDATION: OK (reference replay)" in (
            directory / "consumer.log").read_text(errors="replace")
        result["status"] = "passed" if consumer["returncode"] == 0 and accepted else "consumer_failed"
    (directory / "result.json").write_text(json.dumps(result, indent=2) + "\n")
    print(f"{name:10} {arbiter:3} {reduction:8} {result['status']}"
          f" WCET={result.get('wcet', 'unavailable')}", flush=True)
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, required=True)
    parser.add_argument("--output", type=Path, default=ROOT / "benchmark-results")
    parser.add_argument("--benchmarks", nargs="+")
    parser.add_argument("--arbiters", nargs="+", choices=["lr", "tdm"], default=["lr", "tdm"])
    parser.add_argument("--reductions", nargs="+", choices=["reduced", "original"],
                        default=["reduced", "original"])
    parser.add_argument("--timeout", type=float, default=120,
                        help="Maximum wall seconds for each supplier or consumer process")
    parser.add_argument("--jobs", type=int, default=1)
    parser.add_argument("--heap-mb", type=int, default=1024,
                        help="Maximum Haskell heap per process in MiB")
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    args.output = args.output.resolve()
    if args.timeout <= 0 or args.jobs < 1 or args.heap_mb < 1:
        parser.error("timeout, jobs and heap-mb must be positive")
    table = json.loads((ROOT / "benchmarks" / "published-table6.json").read_text())
    published = table["benchmarks"]
    names = args.benchmarks or list(published)
    for name in names:
        if Path(name).name != name or not (ROOT / "data" / f"{name}.s").is_file():
            parser.error(f"unknown benchmark: {name}")
    # A fresh destination prevents mixing results or silently replacing evidence.
    args.output.mkdir(parents=True, exist_ok=False)
    diff = command_output(["git", "diff", "HEAD"])
    source_paths = sorted(path for parent in ["src", "app", "tests", "scripts", "data"]
                          for path in (ROOT / parent).rglob("*")
                          if path.is_file() and path.suffix in {".hs", ".c", ".s", ".py"})
    source_paths += [path for path in [ROOT / "wcetac.cabal", ROOT / "cabal.project",
                                      ROOT / "cabal.project.freeze"] if path.exists()]
    manifest = {"started_utc": datetime.datetime.now(datetime.timezone.utc).isoformat(),
                "revision": command_output(["git", "rev-parse", "HEAD"]),
                "git_status": command_output(["git", "status", "--short"]),
                "tracked_diff_sha256": hashlib.sha256((diff or "").encode()).hexdigest(),
                "platform": platform.platform(), "python": platform.python_version(),
                "ghc": command_output(["ghc", "--numeric-version"]),
                "binary": str(args.binary), "binary_sha256": digest(args.binary),
                "linked_libraries": command_output(["ldd", str(args.binary)]),
                "source_sha256": {str(path.relative_to(ROOT)): digest(path) for path in source_paths},
                "timeout_seconds": args.timeout, "jobs": args.jobs,
                "heap_limit_mib": args.heap_mb,
                "checker": "reference replay; not the published one-pass checker",
                "comparison": "Table 6 is historical context, not a pass/fail oracle; input/build equivalence is unproven"}
    (args.output / "manifest.json").write_text(json.dumps(manifest, indent=2) + "\n")
    combinations = [(name, arbiter, reduction) for name in names
                    for arbiter in args.arbiters for reduction in args.reductions]
    pool = concurrent.futures.ThreadPoolExecutor(max_workers=args.jobs)
    futures = [pool.submit(run_case, args, *case, published) for case in combinations]
    interrupted = False
    try:
        for future in concurrent.futures.as_completed(futures):
            future.result()
    except KeyboardInterrupt:
        interrupted = True
        with ACTIVE_LOCK:
            STOP.set()
            for process in ACTIVE:
                kill_process(process)
        print("Interrupted; cancelling pending cases and retaining completed results.", flush=True)
    finally:
        pool.shutdown(wait=True, cancel_futures=interrupted)
    results = [json.loads(path.read_text()) for path in sorted(args.output.glob("*/result.json"))]
    manifest["interrupted"] = interrupted
    manifest["completed_cases"] = len(results)
    manifest["requested_cases"] = len(combinations)
    (args.output / "manifest.json").write_text(json.dumps(manifest, indent=2) + "\n")
    (args.output / "results.json").write_text(json.dumps(results, indent=2) + "\n")
    passed = sum(result["status"] == "passed" for result in results)
    print(f"{passed}/{len(combinations)} supplier/consumer runs passed; results: {args.output}")
    return 130 if interrupted else (0 if passed == len(combinations) else 1)


if __name__ == "__main__":
    raise SystemExit(main())
