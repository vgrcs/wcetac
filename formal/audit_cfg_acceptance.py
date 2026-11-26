#!/usr/bin/env python3
"""Kernel-check the exposed CFG acceptance chain against matching source files.

Run in the pinned opam switch after compilation. This checks existing artifacts;
it does not replace a clean build, extraction tests, or review of theorem premises.
"""
import argparse
import hashlib
import json
from pathlib import Path
import re
import subprocess

from proof_layers import module_dependencies

ROOT = Path(__file__).resolve().parent
STATEMENTS = {
    "CfgRoundRobinTermination": ["rr_trace_append", "rr_trace_empty", "cfg_rr_absent_maximal", "cfg_rr_round_capacity", "cfg_rr_initialized_finite_terminal"],
    "CfgRoundRobinExistence": ["cfg_rr_finite_exists_and_bounded"],
    "CfgRoundRobinFinite": ["cfg_rr_finite_maximal_bound"],
    "RoundRobinTerminationTests": ["rr_terminal_zero_rounds", "rr_empty_preserves_rotation_and_last", "rr_always_competing_still_completes", "rr_two_units_need_four_grants"],
    "CfgLRResourceTermination": ["resource_trace_append", "resource_trace_empty", "cfg_resource_absent_maximal", "cfg_resource_nonterminal_successor", "cfg_resource_round_capacity", "cfg_resource_initialized_finite_terminal"],
    "CfgLRResourceExistence": ["cfg_resource_finite_exists_and_bounded"],
    "LRResourceTerminationTests": ["absent_source_zero_rounds", "empty_trace_preserves_source_and_service", "resource_append_preserves_duplicate_events"],
    "LRIndexedDeparture": ["indexed_contract_departure_step"],
    "MachineResourceTrace": ["machine_resource_round_matches", "machine_service_matches_resource", "machine_resource_request_origin", "machine_coherent_trace_erases"],
    "CfgLRResourceRefinement": ["cfg_resource_round_service", "cfg_resource_trace_coherent", "cfg_resource_round_graph", "cfg_resource_to_flow", "cfg_observed_service_labels", "cfg_resource_to_cfg"],
    "CfgLRResourceFinite": ["cfg_resource_maximal_coherent", "cfg_resource_finite_maximal_bound"],
    "LRResourceRefinementTests": ["request_uses_actual_clock_and_original_owner", "equal_arrival_size_does_not_merge_identities", "fractional_recorded_departure", "wrong_request_departure_rejected", "no_request_does_not_reset_history", "raw_late_departure_needs_resource_contract", "countdown_preparation_emits_its_own_miss", "miss_cannot_be_paired_with_idle"],
    "LocalBlockingService": ["blocking_completion_exact", "blocking_completion_exists", "blocking_pending_service", "blocking_pending_progress", "blocking_internal_decreases", "blocking_no_submit_while_pending"],
    "CfgBlockingService": ["cfg_blocking_update_retime", "cfg_running_trace_blocking_retime", "cfg_blocking_trace_sound", "cfg_blocking_trace_resource", "cfg_blocking_transaction_releases"],
    "CfgSourceBlocking": ["cfg_blocking_maximal_equivalent", "cfg_source_blocking_terminates_within_bound", "cfg_source_blocking_maximal_bound", "cfg_source_blocking_no_infinite"],
    "CfgSourceTermination": ["cfg_source_terminates_within_bound"],
    "CfgFiniteExistence": ["cfg_completed_terminal_running_prefix", "cfg_initialized_finite_terminal"],
    "CfgSourceSoundness": ["cfg_source_maximal_bound", "cfg_source_no_infinite", "cfg_source_accepted_steps"],
    "CfgAssemblyCheck": ["cfg_source_accepted_refines", "cfg_source_lr_accepted_refines"],
    "MemoryAssemblyCheck": ["memory_source_accepted_refines", "memory_source_lr_accepted_refines"],
    "CfgDiagnosticBytes": ["cfg_diagnostic_bytes_refines"],
    "MemoryPipelineDiagnosticBytes": ["memory_diagnostic_bytes_refines"],
    "LRDiagnostic": ["cfg_lr_diagnostic_bytes_refines", "memory_lr_diagnostic_bytes_refines"],
    "CfgFiniteCertificate": ["cfg_finite_maximal_bound", "cfg_finite_no_infinite"],
    "MemoryPipelineFinite": ["memory_finite_maximal_bound", "memory_finite_no_infinite"],
    "CfgLRFinite": ["cfg_lr_finite_maximal_bound", "cfg_lr_finite_no_infinite",
                    "memory_lr_finite_maximal_bound", "memory_lr_finite_no_infinite"],
}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("build", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--polyhedra", type=Path, required=True)
    args = parser.parse_args()
    build, output = args.build.resolve(), args.output.resolve()
    if output == ROOT or ROOT in output.parents:
        parser.error("audit artifacts must be outside formal/")
    output.mkdir(parents=True, exist_ok=True)
    sources = {"WcetProof." + p.stem: p for d in ("theories", "tests")
               for p in (ROOT / d).glob("*.v")}
    sources.update({"WcetPolyhedra." + p.stem: p
                    for p in (ROOT / "vendor/coq-polyhedra").glob("*.v")})
    sources.update({"MenhirLib." + p.stem: p
                    for p in (ROOT / "vendor/coq-menhirlib").glob("*.v")})
    pending = ["WcetProof." + m for m in STATEMENTS]
    hashes = {}
    while pending:
        module = pending.pop()
        if module in hashes:
            continue
        source = sources[module]
        directory = (args.polyhedra if module.startswith("WcetPolyhedra.") else
                     build / "menhirlib" if module.startswith("MenhirLib.") else build)
        compiled_source = directory / source.name
        if source.read_bytes() != compiled_source.read_bytes():
            raise ValueError("build/source mismatch: " + module)
        if not compiled_source.with_suffix(".vo").is_file():
            raise ValueError("missing compiled module: " + module)
        hashes[module] = hashlib.sha256(source.read_bytes()).hexdigest()
        pending.extend(module_dependencies(compiled_source.with_suffix(".glob").read_text(), module))
    load = ["-Q", str(build), "WcetProof", "-Q", str(args.polyhedra.resolve()),
            "WcetPolyhedra", "-R", str(build / "menhirlib"), "MenhirLib"]
    modules = ["WcetProof." + m for m in STATEMENTS]
    with (output / "kernel.log").open("w") as log:
        subprocess.run(["rocq", "check", "-silent", *load, *modules],
                       stdout=log, stderr=subprocess.STDOUT, check=True)
    names = [m + "." + n for m, ns in STATEMENTS.items() for n in ns]
    text = "Require Import " + " ".join(modules) + ".\n"
    for name in names:
        text += ('Check ' + name + '.\nGoal True. idtac "BEGIN ' + name +
                 '". exact I. Qed.\nPrint Assumptions ' + name +
                 '.\nGoal True. idtac "END". exact I. Qed.\n')
    audit = output / "AcceptanceAudit.v"
    audit.write_text(text)
    result = subprocess.run(["rocq", "c", *load, str(audit)],
                            text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    (output / "assumptions.log").write_text(result.stdout)
    result.check_returncode()
    allowed = json.loads((ROOT / "assumptions.json").read_text())["allowed"]
    reports = []
    for name in names:
        blocks = re.findall(r"BEGIN " + re.escape(name) + r"\n(.*?)\nEND", result.stdout, re.S)
        if len(blocks) != 1:
            raise ValueError("missing assumption output: " + name)
        axioms = re.findall(r"^(\S+)\s*:", blocks[0], re.M)
        axioms = [a for a in axioms if a != "Axioms"]
        if set(axioms) - set(allowed):
            raise ValueError("unexpected assumptions: " + str(axioms))
        if not axioms and "Closed under the global context" not in blocks[0]:
            raise ValueError("unrecognized assumption output: " + name)
        reports.append({"statement": name, "assumptions": axioms})
    report = {"scope": "acceptance chain; not whole-project release validation",
              "kernel_checked": modules, "source_hashes": hashes, "statements": reports}
    (output / "report.json").write_text(json.dumps(report, indent=2) + "\n")
    print(f"Checked {len(names)} acceptance statements and {len(hashes)} matching dependency sources")


if __name__ == "__main__":
    main()
