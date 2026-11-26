#!/usr/bin/env python3
"""Test separate value production, potential inference and pure count checking."""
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
    workspace = build / "assembly-potential-runtime"
    if workspace == ROOT or ROOT in workspace.parents:
        parser.error("runtime artifacts must stay outside formal sources")
    workspace.mkdir(parents=True, exist_ok=True)
    for source in [ROOT / "extraction/ExtractAssemblyPotential.v",
                   runtime_source('assembly_potential_driver.ml'),
                   runtime_source('assembly_potential_checker_tests.ml')]:
        shutil.copy2(source, workspace / source.name)
    subprocess.run([os.environ.get("WCETAC_ROCQ", "rocq"), "c", "-Q", str(build), "WcetProof",
                    "-R", str(build / "menhirlib"), "MenhirLib", "ExtractAssemblyPotential.v"],
                   cwd=workspace, check=True)
    kernel = (workspace / "assembly_potential_checker.ml").read_text()
    for forbidden in ["value_analyze", "value_iterate", "value_expand", "value_threshold", "value_merge_thresholds", "value_program_thresholds", "potential_infer",
                      "potential_try", "potential_relax", "affine_infer", "affine_try", "affine_relax", "affine_candidate", "progress_infer", "progress_relax", "glp_simplex"]:
        if forbidden in kernel:
            raise AssertionError(f"search leaked into checking kernel: {forbidden}")
    compiler = ["ocamlfind", "ocamlopt", "-thread", "-package", "zarith,rocq-runtime.kernel", "-linkpkg"]
    checker = workspace / "potential-checker-tests"
    subprocess.run([*compiler, "assembly_potential_checker.mli", "assembly_potential_checker.ml",
                    "assembly_potential_checker_tests.ml", "-o", str(checker)], cwd=workspace, check=True)
    subprocess.run([str(checker)], cwd=workspace, check=True)
    producer = workspace / "wcetac-assembly-counts"
    subprocess.run([*compiler, "assembly_potential.mli", "assembly_potential.ml",
                    "assembly_potential_driver.ml", "-o", str(producer)], cwd=workspace, check=True)
    records = []

    def check(name, source, *, register="0", lo="1", hi="3", flag="0", value_rounds="20",
              site="4", potential_rounds="10", progress_rounds=None, extra=(), expected="PrefixCountBound", bound=None):
        path = workspace / (name + ".s")
        path.write_text(source)
        command = [str(producer), str(path), register, lo, hi, flag, value_rounds, site, potential_rounds]
        if progress_rounds is not None:
            command.append(progress_rounds)
        command.extend(extra)
        result = subprocess.run(command, text=True, capture_output=True, timeout=30)
        fields = dict(line.split("=", 1) for line in result.stdout.splitlines() if "=" in line)
        if result.returncode != (2 if expected == "Unknown" else 0) or fields.get("RESULT") != expected:
            raise AssertionError((name, result.returncode, result.stdout, result.stderr))
        if expected != "Unknown" and "," not in site and fields.get("COUNT_PC") != site:
            raise AssertionError((name, "missing legacy singleton site", fields))
        if bound is not None and fields.get("BOUND") != str(bound):
            raise AssertionError((name, "wrong bound", fields))
        if expected != "Unknown" and fields.get("SCOPE") != "sequential-assembly-source":
            raise AssertionError((name, "missing source-facing scope", fields))
        records.append({"name": name, "result": expected, "output": result.stdout})
        return fields

    source = "loop:\nadd r1,r1,#1\nsub r0,r0,#1\ncmp r0,#0\nbne loop\n"
    small = check("body", source, bound=3)
    large = check("million", source, hi="1000000", bound=1000000)
    assert small["VALUE_ROWS"] == large["VALUE_ROWS"]
    check("branch", source, site="12", bound=3)
    check("header", source, site="0", bound=3)
    check("entry-zero-flag", source, flag="1", bound=3)
    check("different-register", source.replace("r0", "r3"), register="3", bound=3)
    check("alias-register", source.replace("r0", "sl"), register="10", bound=3)
    check("value-budget", source, value_rounds="0", expected="Unknown")
    check("potential-budget", source, site="12", potential_rounds="0", expected="Unknown")
    check("infinite-counted-loop", "loop:\nbne loop\n", site="0", expected="Unknown")
    check("wrapping-countdown", source, lo="0", hi="0", expected="Unknown")
    check("unsupported-memory", "ldr r0,[r1]\n", site="0", expected="Unknown")
    check("absent-site", source, site="16", expected="Unknown")
    check("bad-register", source, register="15", expected="Unknown")
    check("bad-interval", source, lo="4", hi="3", expected="Unknown")
    check("pc-operand", "add r0,pc,#1\n", site="0", expected="Unknown")
    total_small = check("terminating-body", source, progress_rounds="10", expected="TerminatingCountBound", bound=3)
    total_large = check("terminating-million", source, hi="1000000", progress_rounds="10", expected="TerminatingCountBound", bound=1000000)
    assert total_small["PROGRESS_CAP"] == total_large["PROGRESS_CAP"] == "3"
    assert total_small["VALUE_ROWS"] == total_large["VALUE_ROWS"]
    check("terminating-branch", source, site="12", progress_rounds="10", expected="TerminatingCountBound", bound=3)
    check("terminating-header", source, site="0", progress_rounds="10", expected="TerminatingCountBound", bound=3)
    check("terminating-alias", source.replace("r0", "sl"), register="10", progress_rounds="10", expected="TerminatingCountBound", bound=3)
    check("progress-budget", source, progress_rounds="0", expected="Unknown")
    check("negative-progress-budget", source, progress_rounds="-1", expected="Unknown")
    # pc=4 exists but is unreachable: the count bound succeeds while the
    # reachable pc=0 loop diverges without visiting the counted instruction.
    spin = "spin:\nbne spin\nsub r0,r0,#1\n"
    check("zero-count-divergence-prefix", spin)
    check("zero-count-divergence-total", spin, progress_rounds="10", expected="Unknown")
    check("source-extra-operands", "sub r0,r0,#1,r1", site="0", expected="Unknown")
    check("source-unresolved-label", "bne missing", site="0", expected="Unknown")
    check("source-repeated-label", "loop:;sub r0,r0,#1;loop:", site="0", expected="Unknown")
    check("source-label-alias", source.replace("loop:", "entry:;loop:"), progress_rounds="10", expected="TerminatingCountBound", bound=3)
    check("affine-negative", "loop:;add r0,r0,#1;cmp r0,#0;bne loop", lo="-3", hi="-1", site="0",
          progress_rounds="10", expected="TerminatingCountBound", bound=3)
    check("affine-scaled", source, site="4,12", progress_rounds="10", expected="TerminatingCountBound", bound=6)
    pair = "first:;sub r0,r0,#1;cmp r0,#0;bne first;second:;sub r1,r1,#1;cmp r1,#0;bne second"
    check("affine-pair", pair, site="0,12", value_rounds="30", potential_rounds="15", progress_rounds="15",
          extra=("--initial", "1", "1", "2"), expected="TerminatingCountBound", bound=5)
    check("affine-candidate-zero", source, extra=("--candidate-budget", "0"), expected="Unknown")
    check("affine-candidate-negative", source, extra=("--candidate-budget", "-1"), expected="Unknown")
    check("affine-single-budget", source, site="4,12", extra=("--candidate-budget", "15"), expected="Unknown")
    check("affine-duplicate-sites", source, site="4,4,12", progress_rounds="10", expected="TerminatingCountBound", bound=6)
    check("affine-repeated-input", source, extra=("--initial", "0", "1", "2"), expected="Unknown")
    check("affine-bad-extra-input", source, extra=("--initial", "15", "1", "2"), expected="Unknown")
    check("affine-pair-small-budget", pair, site="0,12", value_rounds="30", potential_rounds="15",
          extra=("--initial", "1", "1", "2", "--candidate-budget", "60"), expected="Unknown")
    up = "loop:;add r0,r0,#1;cmp r0,#5;bne loop"
    comparison_small = check("comparison-up", up, lo="0", hi="0", site="0", progress_rounds="10", expected="TerminatingCountBound", bound=5)
    check("comparison-down", "loop:;sub r0,r0,#1;cmp r0,#2;bne loop", lo="5", hi="7", site="0",
          progress_rounds="10", expected="TerminatingCountBound", bound=5)
    check("comparison-beq", "loop:;add r0,r0,#1;cmp r0,#5;beq done;bne loop;done:", lo="0", hi="0", site="0",
          progress_rounds="10", expected="TerminatingCountBound", bound=5)
    pretest = "loop:;cmp r0,#5;beq done;add r0,r0,#1;cmp r0,#5;bne loop;done:"
    check("comparison-zero-trip", pretest, lo="5", hi="5", site="8", progress_rounds="10", expected="TerminatingCountBound", bound=0)
    check("comparison-pretest-range", pretest, lo="0", hi="5", site="8", progress_rounds="10", expected="TerminatingCountBound", bound=5)
    check("comparison-unsigned-literal", "loop:;add r0,r0,#1;cmp r0,#4294967295;bne loop", lo="-3", hi="-3", site="0",
          progress_rounds="10", expected="TerminatingCountBound", bound=2)
    check("comparison-register-unsupported", "cmp r0,r1", expected="Unknown")
    check("comparison-too-large", "cmp r0,#4294967296", expected="Unknown")
    check("comparison-beq-missing", "beq missing", expected="Unknown")
    check("comparison-up-budget", up, lo="0", hi="0", site="0", value_rounds="0", expected="Unknown")
    comparison_large = check("comparison-large-limit", up.replace("#5", "#1000000"), lo="0", hi="0", site="0", progress_rounds="10",
          expected="TerminatingCountBound", bound=1000000)
    assert comparison_small["VALUE_ROWS"] == comparison_large["VALUE_ROWS"]
    assert comparison_small["PROGRESS_CAP"] == comparison_large["PROGRESS_CAP"]
    check("comparison-unreachable-limit", "loop:;add r0,r0,#2;cmp r0,#5;bne loop", lo="0", hi="0", site="0",
          progress_rounds="10", expected="Unknown")
    check("comparison-ordering-unsupported", "cmp r0,#5;bge done;done:", site="0", expected="Unknown")
    report = {"passed": True, "producer_checks": len(records), "independent_checker_checks": 55,
              "no_producer_search_in_checker": True, "records": records, "executable": str(producer),
              "scope": "prefix-count and terminating-count routes for the declared assembly source semantics; no WCET claim"}
    if args.report:
        args.report.write_text(json.dumps(report, indent=2) + "\n")
    print(f"assembly source counts/progress: {len(records)} producer and 55 independent checker checks passed")


if __name__ == "__main__":
    main()
