#!/usr/bin/env python3
"""Extract and test the standalone sequential value analyzer (not WCET/counts)."""
from runtime_paths import runtime_source
import argparse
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
    workspace = build / "assembly-values-runtime"
    if workspace == ROOT or ROOT in workspace.parents:
        parser.error("runtime artifacts must remain outside formal sources")
    workspace.mkdir(parents=True, exist_ok=True)
    for source in [ROOT / "extraction/ExtractAssemblyValues.v", runtime_source('assembly_values_driver.ml')]:
        shutil.copy2(source, workspace / source.name)
    subprocess.run([os.environ.get("WCETAC_ROCQ", "rocq"), "c", "-Q", str(build), "WcetProof",
                    "-R", str(build / "menhirlib"), "MenhirLib", "ExtractAssemblyValues.v"],
                   cwd=workspace, check=True)
    executable = workspace / "wcetac-assembly-values"
    subprocess.run(["ocamlfind", "ocamlopt", "-thread", "-package", "zarith,rocq-runtime.kernel",
                    "-linkpkg", "assembly_values.mli", "assembly_values.ml",
                    "assembly_values_driver.ml", "-o", str(executable)], cwd=workspace, check=True)
    records = []

    def check(name, source, lo="1", hi="3", flag="0", fuel="20", expected="InductiveInvariant"):
        path = workspace / (name + ".s")
        path.write_text(source)
        result = subprocess.run([str(executable), str(path), lo, hi, flag, fuel],
                                text=True, capture_output=True, timeout=30)
        if result.returncode != (0 if expected == "InductiveInvariant" else 2) or f"RESULT={expected}\n" not in result.stdout:
            raise AssertionError((name, result.returncode, result.stdout, result.stderr))
        records.append({"name": name, "result": expected, "output": result.stdout})
        return result.stdout

    source = "main:\nloop:\nadd r1,r1,#1\nsub r0,r0,#1\ncmp r0,#0\nbne loop\n"
    small = check("countdown", source)
    large = check("million", source, hi="1000000")
    assert "PC=0 Z=0 r0=[1,3]" in small
    assert "PC=16 Z=1 r0=[0,0]" in small
    assert "PC=0 Z=0 r0=[1,1000000]" in large
    assert next(x for x in small.splitlines() if x.startswith("ROWS=")) == next(
        x for x in large.splitlines() if x.startswith("ROWS="))
    check("entry-flag-true", source, flag="1")
    renamed = check("different-register", "add r3,r0,#0\nloop:\nsub r3,r3,#1\ncmp r3,#0\nbne loop\n")
    assert "r3=[0,0]" in next(x for x in renamed.splitlines() if x.startswith("PC=16 "))
    check("infinite-branch-has-invariant", "loop:\nbne loop\n", fuel="0")
    check("budget-exhausted", source, fuel="0", expected="Unknown")
    check("unsupported-load", "ldr r0,[r1]\n", expected="Unknown")
    check("invalid-interval", source, lo="4", hi="3", expected="Unknown")
    check("invalid-word", source, hi="2147483648", expected="Unknown")
    check("invalid-flag", source, flag="2", expected="Unknown")
    check("missing-target", "bne absent\n", expected="Unknown")
    check("duplicate-label", "loop:\nloop:\nsub r0,r0,#1\n", expected="Unknown")
    wrapped = check("word-wrap", "add r0,r0,#1\n", lo="2147483647", hi="2147483647")
    assert "PC=4 Z=0 r0=[-2147483648,-2147483648]" in wrapped
    check("empty", "")
    up = check("nonzero-limit", "loop:;add r0,r0,#1;cmp r0,#5;bne loop", lo="0", hi="0")
    assert "PC=12 Z=1 r0=[5,5]" in up
    beq = check("equal-branch", "loop:;add r0,r0,#1;cmp r0,#5;beq done;bne loop;done:", lo="0", hi="0")
    assert "PC=16 Z=1 r0=[5,5]" in beq
    check("nonzero-register-compare-unsupported", "cmp r0,r1", expected="Unknown")
    check("compare-literal-overflow", "cmp r0,#4294967296", expected="Unknown")
    report = {"passed": True, "checks": len(records), "records": records,
              "executable": str(executable), "scope": "value invariants for decoded typed image; no loop-count or WCET result"}
    if args.report:
        args.report.write_text(json.dumps(report, indent=2) + "\n")
    print(f"assembly value analysis: {len(records)} checks passed")


if __name__ == "__main__":
    main()
