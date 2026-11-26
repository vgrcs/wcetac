#!/usr/bin/env python3
"""Rebuild the standalone extracted LR consumer and run independent-process tests."""
from runtime_paths import runtime_source
import argparse
from pathlib import Path
import shutil
import subprocess

ROOT = Path(__file__).resolve().parent
parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("proofs", type=Path)
parser.add_argument("build", type=Path, help="external extraction/build directory")
args = parser.parse_args()
build = args.build.resolve()
build.mkdir(parents=True, exist_ok=True)
for source in (ROOT / "extraction/ExtractLRConsumer.v", runtime_source('lr_verify.ml')):
    shutil.copy2(source, build / source.name)
subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()), "WcetProof",
                "ExtractLRConsumer.v"], cwd=build, check=True)
kernel = (build / "lr_verified.ml").read_text()
for forbidden in ("cfg_produce", "glpk", "worklist", "stabilize", "infer_", "order_covered", "potential_offset", "integer_list_lookup"):
    assert forbidden not in kernel, f"unexpected producer symbol: {forbidden}"
subprocess.run(["ocamlfind", "ocamlopt", "-thread", "-package", "zarith,rocq-runtime.kernel",
                "-linkpkg", "lr_verified.mli", "lr_verified.ml", "lr_verify.ml",
                "-o", "lr-verify"], cwd=build, check=True)
subprocess.run(["python3", str(ROOT / "test_lr_consumer.py"), str(args.proofs.resolve()),
                str(build / "lr-verify")], check=True)
