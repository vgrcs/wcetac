#!/usr/bin/env python3
"""Extract and exercise the typed assembly value/count and timing consumer.

Run through the locked opam switch after the proof build:
  python3 formal/test_assembly_capacity.py BUILD_DIRECTORY --report REPORT.json

Fixtures are precomputed in Rocq. The OCaml harness supplies immutable typed
data and mutations; it generates neither successors nor inclusion decisions.
This artifact has no byte decoder and does not replace the public CLI.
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
    proofs = [build / "AssemblyCapacityConsumer.vo", build / "AssemblyCapacityTests.vo"]
    sources = [ROOT / "extraction" / "ExtractAssemblyCapacity.v", runtime_source('assembly_capacity_tests.ml')]
    for source in proofs + sources:
        if not source.is_file():
            parser.error(f"missing source: {source}")
    with tempfile.TemporaryDirectory(prefix="wcetac-collecting-consumer-") as temporary:
        workspace = Path(temporary)
        for source in sources:
            shutil.copy2(source, workspace / source.name)
        load_path = ["-Q", str(build), "WcetProof", "-R", str(build / "menhirlib"), "MenhirLib"]
        if (build / "polyhedra").is_dir():
            load_path += ["-Q", str(build / "polyhedra"), "WcetPolyhedra"]
        rocq = os.environ.get("WCETAC_ROCQ", "rocq")
        subprocess.run([rocq, "c"] + load_path + ["ExtractAssemblyCapacity.v"], cwd=workspace, check=True)
        generated_text = (workspace / "assembly_capacity.ml").read_text()
        forbidden = ["timing_test_expand", "timing_test_children", "invariant_test_find_reference", "order_infer", "polynomial_search"]
        forbidden += ["let check_count ", "let rec check_count ", "count_shape_ok", "count_transfers_ok"]
        found = [name for name in forbidden if name in generated_text]
        if found:
            raise RuntimeError(f"test producer leaked into consumer extraction: {found}")
        subprocess.run(["ocamlfind", "ocamlopt", "-thread", "-package",
                        "zarith,rocq-runtime.kernel", "-linkpkg", "assembly_capacity.mli", "assembly_capacity.ml",
                        "assembly_capacity_tests.ml", "-o", "assembly-capacity-tests"], cwd=workspace, check=True)
        result = subprocess.run([str(workspace / "assembly-capacity-tests")], check=True, text=True, capture_output=True)
        generated = {name: hashlib.sha256((workspace / name).read_bytes()).hexdigest()
                     for name in ["assembly_capacity.ml", "assembly_capacity.mli", "assembly-capacity-tests"]}
    print(result.stdout, end="")
    if args.report:
        args.report.parent.mkdir(parents=True, exist_ok=True)
        report = {
            "scope": "Common ADD/SUB immediate typed value/count and local-memory timing consumer; architectural counts reconstruct LP capacities; no byte codec or public CLI promotion",
            "passed": True,
            "output": result.stdout,
            "producer_search_excluded": True,
            "source_sha256": {str(p): hashlib.sha256(p.read_bytes()).hexdigest()
                              for p in sources + [Path(__file__).resolve()]},
            "proof_sha256": {p.name: hashlib.sha256(p.read_bytes()).hexdigest() for p in proofs},
            "generated_sha256": generated,
        }
        args.report.write_text(json.dumps(report, indent=2) + "\n")


if __name__ == "__main__":
    main()
