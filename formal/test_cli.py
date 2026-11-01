#!/usr/bin/env python3
"""Generate fresh v21 evidence and exercise the extracted component route.

This checks integration, not the still-open whole-machine acceptance theorem.
The existing cabal regression suite exercises semantic and version witnesses.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import subprocess
import tempfile

REPO = Path(__file__).resolve().parent.parent


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--wcetac", required=True, type=Path)
    parser.add_argument("--kernel", required=True, type=Path)
    parser.add_argument("--output", type=Path, default=Path("/tmp/wcetac-formal-cli"))
    args = parser.parse_args()
    executable, kernel = args.wcetac.resolve(), args.kernel.resolve()
    if not executable.is_file() or not kernel.is_file():
        parser.error("both executable files must exist")
    args.output.mkdir(parents=True, exist_ok=True)
    env = dict(os.environ, WCETAC_FORMAL_KERNEL=str(kernel))
    cases = [("benchmarks/proof-audit/loop-bound", name)
             for name in ["direct5", "nested3x2", "branching5"]]
    cases += [("tests/fixtures/timing", name)
              for name in ["shared-return-tail", "helper-first"]]
    results = []
    with tempfile.TemporaryDirectory(prefix="wcetac-formal-cli-") as temporary:
        workspace = Path(temporary)
        for directory, name in cases:
            base = [str(executable), "--datadir", str(REPO / directory), "--formal-components"]
            certificate = workspace / (name + ".bin")
            phases = [("generate", ["--certificate", str(certificate), name]),
                      ("verify", ["--flow-budget", "1", "--verify", str(certificate), name])]
            for phase, options in phases:
                command = base + options
                process = subprocess.run(command, cwd=workspace, env=env, text=True,
                                         stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=180)
                passed = (process.returncode == 0 and "ROCQ COMPONENTS:" in process.stdout
                          and "machine-semantic instantiation remains open" in process.stdout
                          and "ROCQ LOCAL WORK:" in process.stdout
                          and "CERTIFICATE VALIDATION: OK" in process.stdout)
                (args.output / f"{name}-{phase}.log").write_text(process.stdout)
                results.append(dict(case=name, phase=phase, passed=passed,
                                    exit_code=process.returncode, command=command))
        missing_env = dict(env, WCETAC_FORMAL_KERNEL=str(workspace / "absent-kernel"))
        command = [str(executable), "--datadir", str(REPO / cases[0][0]),
                   "--formal-components", "--verify", str(workspace / "direct5.bin"), "direct5"]
        process = subprocess.run(command, cwd=workspace, env=missing_env, text=True,
                                 stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=180)
        (args.output / "missing-kernel.log").write_text(process.stdout)
        results.append(dict(case="missing-kernel", passed=process.returncode != 0 and
                            "CERTIFICATE VALIDATION: OK" not in process.stdout,
                            exit_code=process.returncode, command=command))
    manifest = dict(
        scope="Fresh reference certificates plus extracted component checks; not verified WCET",
        executable_sha256=hashlib.sha256(executable.read_bytes()).hexdigest(),
        kernel_sha256=hashlib.sha256(kernel.read_bytes()).hexdigest(),
        results=results)
    (args.output / "cli-results.json").write_text(json.dumps(manifest, indent=2) + "\n")
    passed = sum(result["passed"] for result in results)
    print(f"{passed}/{len(results)} component CLI checks passed; evidence: {args.output}")
    if passed != len(results):
        raise SystemExit(1)


if __name__ == "__main__":
    main()
