#!/usr/bin/env python3
"""Produce/check the shared countdown witness; no timing-performance claim."""
from pathlib import Path
import argparse
import hashlib
import json
import os
import subprocess

ROOT = Path(__file__).resolve().parent
REPO = ROOT.parents[1]


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def run(command, env=None):
    p = subprocess.run(list(map(str, command)), capture_output=True, text=True,
                       env=env, timeout=120)
    row = {"command": list(map(str, command)), "returncode": p.returncode,
           "stdout": p.stdout, "stderr": p.stderr}
    if p.returncode:
        raise RuntimeError(json.dumps(row, indent=2))
    return row


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("executables", type=Path)
    args = parser.parse_args()
    binaries = args.executables.resolve()
    producer = binaries / "wcetac-cfg-producer"
    checker = binaries / "wcetac-cfg-source-verify"
    bridge = binaries / "cfg_glpk.py"
    if bridge.read_bytes() != (REPO / "formal/runtime/cfg_glpk.py").read_bytes():
        raise SystemExit("Bridge differs from current repository version")
    out = ROOT / "examples/countdown"
    out.mkdir(parents=True, exist_ok=True)
    examples = REPO / "formal/examples/cfg"
    source = out / "countdown.s"
    source.write_bytes((examples / "countdown.s").read_bytes())
    local = out / "local.model"
    local.write_bytes((examples / "three.model").read_bytes())
    lr = out / "lr.model"
    tokens = (examples / "three.lr.model").read_text().split()
    # Independent LR input: theta=1, rho=1/2; retain capacity/initial region.
    tokens[3:7] = ["1", "1", "1", "2"]
    lr.write_text(" ".join(tokens) + "\n")
    records = []
    for profile, model, flags in [("local", local, []), ("lr", lr, ["--lr"])]:
        certificate = out / (profile + ".cert")
        produced = run([producer, "--assembly", *flags, source, model, "0", certificate, bridge])
        checked = run([checker, "--statistics", *flags, source, model, certificate],
                      env=dict(os.environ, PATH="/nonexistent"))
        if "CHECK_RESULT=Accepted" not in checked["stdout"]:
            raise RuntimeError("Consumer did not accept")
        records.append({"profile": profile, "producer": produced, "checker": checked,
                        "certificate_bytes": certificate.stat().st_size,
                        "files": {p.name: sha(p) for p in [source, model, certificate]}})
    cross_command = [checker, source, local, out / "lr.cert"]
    cross = subprocess.run(list(map(str, cross_command)), capture_output=True, text=True,
                           env=dict(os.environ, PATH="/nonexistent"), timeout=120)
    if cross.returncode != 2 or "CHECK_RESULT=Unknown" not in cross.stdout:
        raise RuntimeError("Local route did not classify the LR format as unsupported")
    changed_model = out / "changed-lr.model"
    changed_tokens = lr.read_text().split()
    changed_tokens[3] = "2"
    changed_model.write_text(" ".join(changed_tokens) + "\n")
    mismatch_command = [checker, "--lr", source, changed_model, out / "lr.cert"]
    mismatch = subprocess.run(list(map(str, mismatch_command)), capture_output=True, text=True,
                              env=dict(os.environ, PATH="/nonexistent"), timeout=120)
    if mismatch.returncode != 1 or "CHECK_RESULT=InvalidEvidence" not in mismatch.stdout:
        raise RuntimeError("Changed independent LR parameters were not rejected")
    report = {"scope": "fresh illustrative production and separate-process checking; not a benchmark",
              "initial_r0": 3, "counted_pc": 0,
              "local_delay": "3/2", "lr_theta": "1", "lr_rho": "1/2",
              "instruction_cache_capacity": 3,
              "checker_path": "/nonexistent", "cases": records,
              "cross_model": {"command": list(map(str, cross_command)),
                              "returncode": cross.returncode, "stdout": cross.stdout,
                              "stderr": cross.stderr},
              "changed_parameters": {"command": list(map(str, mismatch_command)),
                                     "returncode": mismatch.returncode,
                                     "stdout": mismatch.stdout, "stderr": mismatch.stderr,
                                     "model_sha256": sha(changed_model)},
              "executables": {str(p): sha(p) for p in [producer, checker, bridge]}}
    (out / "results.json").write_text(json.dumps(report, indent=2) + "\n")
    for record in records:
        print(record["profile"], record["certificate_bytes"], record["checker"]["stdout"])


if __name__ == "__main__":
    main()
