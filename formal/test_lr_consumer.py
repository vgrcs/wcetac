#!/usr/bin/env python3
"""Fresh LR memory evidence and standalone checking; fixture producer is untrusted."""
import argparse
import os
from pathlib import Path
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parent
parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("proofs", type=Path)
parser.add_argument("executable", type=Path)
args = parser.parse_args()
executable = str(args.executable.resolve())
with tempfile.TemporaryDirectory(prefix="wcetac-lr-packet-") as directory:
    work = Path(directory)
    subprocess.run(["python3", str(ROOT / "test_memory_values.py"), str(args.proofs.resolve())],
                   env={**os.environ, "WCETAC_MEMORY_FIXTURE_DIR": directory}, check=True)
    program = [int(x) for x in (work / "program.tokens").read_text().split()]
    old_model = [int(x) for x in (work / "model.tokens").read_text().split()]
    packet = [int(x) for x in (work / "certificate.tokens").read_text().split()]
    assert packet[:4] == [57434343, 3, 3, -2]
    offset = 4
    for expected in (program, old_model):
        size = packet[offset]
        assert packet[offset + 1:offset + 1 + size] == expected
        offset += 1 + size
    body = packet[offset:]
    # One-unit fetches: theta=0,rho=1 gives the fixture's original round charges.
    model = [57435091, 1, old_model[2], 0, 1, 1, 1] + old_model[5:]
    def write(name, tokens):
        path = work / name
        path.write_text(" ".join(map(str, tokens)) + "\n")
        return path
    def bound(model_tokens, cost_body=body):
        return [57434343, 3, 5, -2, len(program), *program, len(model_tokens), *model_tokens, *cost_body]
    def check(model_tokens, certificate, code, expected):
        m = write("lr-model.tokens", model_tokens)
        c = write("lr-certificate.tokens", certificate)
        result = subprocess.run([executable, "memory", str(work / "program.tokens"), str(m), str(c)],
                                env={"PATH": ""}, capture_output=True, text=True)
        assert result.returncode == code, result
        assert expected in result.stdout + result.stderr, result
    check(model, bound(model), 0, "ACCEPTED_BOUND=15/1")
    fractional = [57435091, 1, old_model[2], 1, 2, 2, 1] + old_model[5:]
    check(fractional, bound(fractional), 0, "ACCEPTED_BOUND=15/1")
    changed = [57435091, 1, old_model[2], 2, 1, 1, 1] + old_model[5:]
    check(changed, bound(model), 1, "InvalidEvidence")
    check(changed, bound(changed), 1, "InvalidEvidence")
    check(model, packet, 2, "Unknown")
    wrong_profile = bound(model)
    wrong_profile[2] = 4
    check(model, wrong_profile, 2, "Unknown")
    check(model, bound(model) + [0], 1, "InvalidEvidence")
    malformed = model.copy()
    malformed[4] = 0
    check(malformed, bound(malformed), 1, "InvalidEvidence")
    check(model, [0], 1, "InvalidEvidence")
    huge = work / "huge.tokens"
    huge.write_text(" " * 1048577)
    result = subprocess.run([executable, "memory", str(work / "program.tokens"),
                             str(work / "lr-model.tokens"), str(huge)],
                            env={"PATH": ""}, capture_output=True, text=True)
    assert result.returncode == 2 and "Unknown" in result.stderr, result
    print("LR standalone memory: fresh bound 15, fractional model, identity, charges, profiles, encoding and limits passed with empty PATH.")
