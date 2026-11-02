#!/usr/bin/env python3
"""Exercise the Haskell profile/process boundary without trusting a producer.

The formal extraction tests validate actual kernel semantics. These mock
processes verify CLI routing, independent file arguments, unconditional
post-generation checking, and absence of acceptance on failed processes.
"""
from __future__ import annotations

import argparse
import json
import os
from pathlib import Path
import subprocess
import tempfile


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("executable", type=Path)
    args = parser.parse_args()
    executable = args.executable.resolve()
    passed = 0
    with tempfile.TemporaryDirectory(prefix="wcetac-collecting-cli-") as directory:
        root = Path(directory)
        program, model, certificate = (root / name for name in
                                       ("program typed.txt", "independent model.txt", "evidence cert.txt"))
        program.write_text("independent program\n")
        model.write_text("independent model\n")
        certificate.write_text("existing evidence\n")
        log = root / "calls.jsonl"
        consumer = root / "checker"
        producer = root / "producer"
        consumer.write_text('''#!/usr/bin/env python3
import json, os, sys
from pathlib import Path
with open(os.environ["CLI_TEST_LOG"], "a") as out:
    out.write(json.dumps(["consumer"] + sys.argv[1:]) + "\\n")
mode = os.environ.get("CLI_TEST_MODE", "accepted")
profile = "wrong-profile" if mode == "wrong-profile" else "collecting-numeric-local-v1"
result = {"invalid": "InvalidEvidence", "unknown": "Unknown"}.get(mode, "Accepted")
print("PROFILE=" + profile)
if mode != "missing-result": print("CHECK_RESULT=" + result)
bound = "6/0" if mode == "bad-bound" else "6/1"
print("ACCEPTED_BOUND=" + bound)
if mode == "duplicate-bound": print("ACCEPTED_BOUND=7/1")
print("ANNOTATION_VISITS=10")
sys.exit(1 if mode in ["invalid", "unknown", "nonzero-accepted"] else 0)
''')
        producer.write_text('''#!/usr/bin/env python3
import json, os, sys
from pathlib import Path
with open(os.environ["CLI_TEST_LOG"], "a") as out:
    out.write(json.dumps(["producer"] + sys.argv[1:]) + "\\n")
Path(sys.argv[3]).write_text("untrusted generated evidence\\n")
print("PRODUCER_RESULT=Generated")
sys.exit(1 if os.environ.get("CLI_TEST_MODE") == "producer-fails" else 0)
''')
        consumer.chmod(0o755)
        producer.chmod(0o755)
        environment = dict(os.environ, WCETAC_COLLECTING_KERNEL=str(consumer),
                           WCETAC_COLLECTING_PRODUCER=str(producer), CLI_TEST_LOG=str(log))
        base = [str(executable), "--profile=collecting-numeric", "--model-file", str(model), str(program)]

        def run(extra: list[str], *, mode: str = "accepted", success: bool = False,
                missing_consumer: bool = False, missing_producer: bool = False,
                command: list[str] | None = None) -> tuple[str, list[list[str]]]:
            nonlocal passed
            log.write_text("")
            env = dict(environment, CLI_TEST_MODE=mode)
            if missing_consumer:
                env["WCETAC_COLLECTING_KERNEL"] = str(root / "missing-checker")
            if missing_producer:
                env["WCETAC_COLLECTING_PRODUCER"] = str(root / "missing-producer")
            result = subprocess.run((command or base) + extra, env=env, text=True,
                                    stdout=subprocess.PIPE, stderr=subprocess.STDOUT, check=False)
            assert (result.returncode == 0) == success, (mode, result.stdout)
            assert ("CERTIFICATE VALIDATION: OK (verified" in result.stdout) == success, result.stdout
            if "collecting-numeric" in " ".join(command or base):
                assert "READING ASSEMBLER" not in result.stdout, result.stdout
                assert "USING THE LR-SERVER" not in result.stdout, result.stdout
            passed += 1
            return result.stdout, [json.loads(line) for line in log.read_text().splitlines()]

        verify = ["--verify", str(certificate)]
        output, calls = run(verify, success=True)
        assert calls == [["consumer", str(program), str(model), str(certificate)]]
        assert "bound 6/1" in output
        output, calls = run(["--certificate", str(certificate), "--flow-budget=37"], success=True)
        assert calls == [["producer", str(program), str(model), str(certificate), "37"],
                         ["consumer", str(program), str(model), str(certificate)]]
        for mode in ["invalid", "unknown", "wrong-profile", "missing-result", "bad-bound",
                     "duplicate-bound", "nonzero-accepted"]:
            _, calls = run(verify, mode=mode)
            assert len(calls) == 1 and calls[0][0] == "consumer"
        _, calls = run(["--certificate", str(certificate)], mode="invalid")
        assert [call[0] for call in calls] == ["producer", "consumer"]
        _, calls = run(["--certificate", str(certificate)], mode="producer-fails")
        assert [call[0] for call in calls] == ["producer"]
        output, calls = run(verify, missing_consumer=True)
        assert "UNKNOWN" in output and not calls
        output, calls = run(["--certificate", str(certificate)], missing_producer=True)
        assert "UNKNOWN" in output and not calls
        for flag in ["--tdm", "-t", "--tdm=false", "--lr", "--lr=false", "--lr-latency=1",
                     "--lrlatency=1", "--lr-lat=1", "--lrlat=1", "--lr-rate=1/2", "--lrrate=1/2", "--one-pass",
                     "--onepass=false", "-o", "--formal-components", "--formalcomponents=false",
                     "--noreduce", "-n"]:
            output, calls = run(verify + [flag])
            assert "PROFILE ERROR" in output and not calls, (flag, output)
        output, calls = run(verify, command=[str(executable), "--profile=collecting-numeric", str(program)])
        assert "requires an independent --model-file" in output and not calls
        output, calls = run(verify, command=[str(executable), "--profile=unrecognized", str(program)])
        assert "unknown profile" in output and not calls
        output, calls = run(verify, command=[str(executable), "--model-file", str(model), str(program)])
        assert "--model-file requires --profile" in output and not calls
    print(f"collecting CLI process boundary: {passed} checks passed")


if __name__ == "__main__":
    main()
