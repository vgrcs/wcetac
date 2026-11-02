#!/usr/bin/env python3
# SPDX-License-Identifier: BSD-3-Clause
"""Check actual generated collecting files through the public Haskell CLI."""
from __future__ import annotations

import argparse
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("executable", type=Path)
    parser.add_argument("runtime_dir", type=Path,
                        help="output of formal/test_collecting_consumer.py")
    parser.add_argument("--report", type=Path)
    args = parser.parse_args()
    executable, runtime = args.executable.resolve(), args.runtime_dir.resolve()
    records = []
    with tempfile.TemporaryDirectory(prefix="wcetac-collecting-actual-cli-") as directory:
        root = Path(directory)
        environment = dict(os.environ,
                           WCETAC_COLLECTING_KERNEL=str(runtime / "wcetac-collecting-checker"),
                           WCETAC_COLLECTING_PRODUCER=str(runtime / "wcetac-collecting-producer"))

        def run(name: str, options: list[str], expected: str, *, verify_only: bool = False) -> str:
            env = dict(environment)
            if verify_only:
                env["WCETAC_COLLECTING_PRODUCER"] = str(root / "producer-must-not-run")
            result = subprocess.run([str(executable), *options], env=env, cwd=root,
                                    text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                                    timeout=120, check=False)
            successful = expected == "Accepted"
            assert (result.returncode == 0) == successful, (name, result.stdout)
            marker = {"Accepted": "CERTIFICATE VALIDATION: OK (verified collecting-numeric-local-v1",
                      "InvalidEvidence": "CERTIFICATE VALIDATION: INVALID EVIDENCE",
                      "Unknown": "UNKNOWN"}[expected]
            assert marker in result.stdout, (name, result.stdout)
            assert "READING ASSEMBLER" not in result.stdout, (name, result.stdout)
            assert "USING THE LR-SERVER" not in result.stdout, (name, result.stdout)
            records.append({"name": name, "result": expected, "exit": result.returncode})
            return result.stdout

        generated = {}
        for fixture in ["empty", "move", "dependent", "overlap", "alias-pc"]:
            program = root / f"{fixture} input.program"
            model = root / f"{fixture} independent.model"
            certificate = root / f"{fixture} generated.cert"
            shutil.copyfile(runtime / f"{fixture}.program", program)
            shutil.copyfile(runtime / f"{fixture}.model", model)
            base = ["--profile=collecting-numeric", "--model-file", str(model), str(program)]
            output = run(fixture + "-generation", base + ["--certificate", str(certificate),
                         "--flow-budget=2000"], "Accepted")
            assert certificate.is_file(), fixture
            output = run(fixture + "-verify-only", base + ["--verify", str(certificate)],
                         "Accepted", verify_only=True)
            if fixture == "empty":
                assert "ACCEPTED_BOUND=0/1" in output
            generated[fixture] = (program, model, certificate)

        program, model, certificate = generated["move"]
        base = ["--profile=collecting-numeric", "--model-file", str(model), str(program)]
        different_program = runtime / "dependent.program"
        run("different-program", ["--profile=collecting-numeric", "--model-file", str(model),
                                  str(different_program), "--verify", str(certificate)],
            "InvalidEvidence", verify_only=True)
        different_model = runtime / "overlap.model"
        run("different-model", ["--profile=collecting-numeric", "--model-file", str(different_model),
                                str(program), "--verify", str(certificate)],
            "InvalidEvidence", verify_only=True)
        for corruption, expected in [("zero-denominator", "InvalidEvidence"),
                                     ("understated-cost", "InvalidEvidence"),
                                     ("wrong-version", "Unknown"),
                                     ("huge-count-metadata", "Unknown")]:
            run(corruption, base + ["--verify", str(runtime / (corruption + ".cert"))],
                expected, verify_only=True)
        exhausted = root / "exhausted.cert"
        run("producer-budget", base + ["--certificate", str(exhausted), "--flow-budget=1"], "Unknown")
        assert not exhausted.exists()
        run("missing-certificate", base + ["--verify", str(root / "missing.cert")],
            "Unknown", verify_only=True)

        # The pre-existing assembly/reference route retains its semantics and
        # never relies on either newly configured collecting executable.
        (root / "reference.s").write_text("\n".join([
            "\t.text", "\t.align\t2", "\t.global\tmain", "\t.type\tmain, %function",
            "main:", "\tmov\tip, sp", "\tstmfd\tsp!, {fp, ip, lr, pc}",
            "\tsub\tfp, ip, #4", "\tsub\tsp, sp, #4", "\tmov\tr0, #3",
            "\tsub\tr0, r0, #1", "\tsub\tsp, fp, #12", "\tldmfd\tsp, {fp, sp, pc}",
            "\t.size\tmain, .-main", ""]))
        reference_certificate = root / "reference.bin"
        reference_env = dict(environment, WCETAC_COLLECTING_KERNEL=str(root / "must-not-run-checker"),
                             WCETAC_COLLECTING_PRODUCER=str(root / "must-not-run-producer"))
        for name, extra in [("reference-generate", ["--certificate", str(reference_certificate)]),
                            ("reference-verify", ["--verify", str(reference_certificate)])]:
            result = subprocess.run([str(executable), "--profile=reference", "--datadir", str(root),
                                     "--noreduce", *extra, "reference"], env=reference_env, cwd=root,
                                    text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                                    timeout=120, check=False)
            assert result.returncode == 0, (name, result.stdout)
            assert "verified collecting-numeric" not in result.stdout, result.stdout
            if name.endswith("verify"):
                assert "CERTIFICATE VALIDATION: OK (reference replay)" in result.stdout, result.stdout
            records.append({"name": name, "result": "reference", "exit": result.returncode})

    report = {"passed": True, "checks": len(records), "records": records,
              "runtime_directory": str(runtime), "executable": str(executable)}
    if args.report:
        args.report.parent.mkdir(parents=True, exist_ok=True)
        args.report.write_text(json.dumps(report, indent=2) + "\n")
    print(f"collecting CLI with actual extracted runtime: {len(records)} checks passed")


if __name__ == "__main__":
    main()
