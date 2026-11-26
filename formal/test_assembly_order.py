#!/usr/bin/env python3
"""Extract and test the experimental typed backward ordering checker."""
from runtime_paths import runtime_source
import argparse
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess

ROOT = Path(__file__).resolve().parent


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("build_dir", type=Path)
    parser.add_argument("--report", type=Path)
    args = parser.parse_args()
    build = args.build_dir.resolve()
    workspace = build / "assembly-order-runtime"
    if workspace == ROOT or ROOT in workspace.parents:
        parser.error("runtime artifacts must remain outside formal sources")
    workspace.mkdir(parents=True, exist_ok=True)
    for source in [ROOT / "extraction/ExtractAssemblyOrder.v", runtime_source('assembly_order_checker_tests.ml')]:
        shutil.copy2(source, workspace / source.name)
    subprocess.run([os.environ.get("WCETAC_ROCQ", "rocq"), "c", "-Q", str(build), "WcetProof",
                    "ExtractAssemblyOrder.v"], cwd=workspace, check=True)
    kernel = (workspace / "assembly_order_checker.ml").read_text()
    for forbidden in ["value_iterate", "value_expand", "value_widen", "affine_infer", "affine_relax", "progress_infer"]:
        if forbidden in kernel:
            raise AssertionError(f"search leaked into checking kernel: {forbidden}")
    executable = workspace / "ordering-checker-tests"
    subprocess.run(["ocamlfind", "ocamlopt", "-package", "zarith", "-linkpkg",
                    "assembly_order_checker.mli", "assembly_order_checker.ml",
                    "assembly_order_checker_tests.ml", "-o", str(executable)], cwd=workspace, check=True)
    result = subprocess.run([str(executable)], cwd=workspace, check=True, timeout=30,
                            text=True, capture_output=True)
    print(result.stdout, end="")
    if result.stdout.strip() != "ordering backward checker: 8 checks passed":
        raise AssertionError(result.stdout)
    if args.report:
        args.report.write_text(json.dumps({
            "passed": True, "checks": 8,
            "scope": "experimental typed ordering/value/affine checker; no source acceptance or termination claim",
            "kernel_sha256": hashlib.sha256(kernel.encode()).hexdigest(),
            "executable": str(executable),
        }, indent=2) + "\n")


if __name__ == "__main__":
    main()
