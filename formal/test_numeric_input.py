#!/usr/bin/env python3
"""Extract and exercise independent typed numeric program/model transport.

Run through the locked opam switch after formal/build.py:
  python3 formal/test_numeric_input.py BUILD_DIRECTORY --report REPORT.json

No WCET certificate is accepted by this decoder. All extraction and OCaml
artifacts are generated in a temporary directory; the reference component
kernel and supplied proof-build directory are not modified.
"""
from runtime_paths import runtime_source
import argparse
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parent


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("build_dir", type=Path)
    parser.add_argument("--report", type=Path)
    args = parser.parse_args()
    build = args.build_dir.resolve()
    proof = build / "NumericInputWire.vo"
    sources = [ROOT / "extraction" / "ExtractNumericInput.v",
               runtime_source('numeric_input_tests.ml')]
    for source in [proof] + sources:
        if not source.is_file():
            parser.error(f"missing source: {source}")
    with tempfile.TemporaryDirectory(prefix="wcetac-numeric-input-") as temporary:
        workspace = Path(temporary)
        for source in sources:
            shutil.copy2(source, workspace / source.name)
        load_path = ["-Q", str(build), "WcetProof"]
        if (build / "polyhedra").is_dir():
            load_path += ["-Q", str(build / "polyhedra"), "WcetPolyhedra"]
        rocq = os.environ.get("WCETAC_ROCQ", "rocq")
        subprocess.run([rocq, "c"] + load_path + ["ExtractNumericInput.v"],
                       cwd=workspace, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-thread", "-package",
                        "zarith,rocq-runtime.kernel", "-linkpkg",
                        "numeric_input.mli", "numeric_input.ml",
                        "numeric_input_tests.ml", "-o", "numeric-input-tests"],
                       cwd=workspace, check=True)
        result = subprocess.run([str(workspace / "numeric-input-tests")],
                                check=True, text=True, capture_output=True)
        generated = {name: hashlib.sha256((workspace / name).read_bytes()).hexdigest()
                     for name in ["numeric_input.ml", "numeric_input.mli",
                                  "numeric-input-tests"]}
    print(result.stdout, end="")
    if args.report:
        args.report.parent.mkdir(parents=True, exist_ok=True)
        report = {
            "scope": "Independent typed numeric transport extraction; no WCET certificate claim",
            "passed": True,
            "output": result.stdout,
            "source_sha256": {str(p): hashlib.sha256(p.read_bytes()).hexdigest()
                              for p in sources + [Path(__file__).resolve()]},
            "proof_sha256": hashlib.sha256(proof.read_bytes()).hexdigest(),
            "generated_sha256": generated,
        }
        args.report.write_text(json.dumps(report, indent=2) + "\n")


if __name__ == "__main__":
    main()
