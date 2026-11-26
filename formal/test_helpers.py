#!/usr/bin/env python3
"""Check the extracted generic invariant and local LR helpers.

Run through the locked opam switch after formal/build.py. Test-only interface
instances exercise extraction; they are not machine semantics or a WCET claim.
"""
from runtime_paths import runtime_source
import argparse
import hashlib
import json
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
    sources = [args.build_dir.resolve() / name for name in ("kernel.mli", "kernel.ml")]
    sources += [runtime_source('helper_tests.ml')]
    for source in sources:
        if not source.is_file():
            parser.error(f"missing source: {source}")
    with tempfile.TemporaryDirectory(prefix="wcetac-extracted-helpers-") as temporary:
        workspace = Path(temporary)
        for source in sources:
            shutil.copy2(source, workspace / source.name)
        command = ["ocamlfind", "ocamlopt", "-thread", "-package",
                   "zarith,rocq-runtime.kernel", "-linkpkg", "kernel.mli",
                   "kernel.ml", "helper_tests.ml", "-o", "helper-tests"]
        subprocess.run(command, cwd=workspace, check=True)
        result = subprocess.run([str(workspace / "helper-tests")], check=True,
                                text=True, capture_output=True)
    print(result.stdout, end="")
    if args.report:
        args.report.parent.mkdir(parents=True, exist_ok=True)
        report = {"scope": "Extraction regressions for generic helpers; no machine/WCET claim",
                  "passed": True, "output": result.stdout,
                  "source_sha256": {str(p): hashlib.sha256(p.read_bytes()).hexdigest()
                                    for p in sources + [Path(__file__).resolve()]}}
        args.report.write_text(json.dumps(report, indent=2) + "\n")


if __name__ == "__main__":
    main()
