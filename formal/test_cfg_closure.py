#!/usr/bin/env python3
"""Extract and exercise the normalized CFG prefix-invariant checker.

Run through the locked opam switch after the proof build:
  python3 formal/test_cfg_closure.py BUILD_DIRECTORY --report REPORT.json

The OCaml worklist calls the extracted transformer until stabilization, then
freezes evidence for independent local checking. Accepted evidence covers concrete successful prefixes. Progress, termination
and WCET remain outside this checker result.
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
    proofs = [build / "CfgLocalClosure.vo", build / "CfgCollectingTests.vo", build / "CfgCheckedInvariant.vo", build / "CfgTimingCoverage.vo", build / "CfgFlowBindingTests.vo", build / "CfgRoundCapacity.vo", build / "CfgFlowCapacityTests.vo", build / "CfgBoundCompositionTests.vo", build / "CfgPositiveBoundFixture.vo", build / "CfgInputAdmissionTests.vo", build / "CfgFiniteCertificateTests.vo", build / "CfgUnconditionalTests.vo", build / "CfgCertificateWire.vo", build / "CfgCertificateWireTests.vo", build / "CfgInputWireTests.vo", build / "CfgBoundWireTests.vo", build / "CfgBudgetTests.vo", build / "CfgDiagnosticBytes.vo"]
    sources = [ROOT / "extraction" / "ExtractCfgClosure.v", runtime_source('cfg_bound_proposal.ml'), runtime_source('cfg_closure_demo.ml')]
    for source in proofs + sources:
        if not source.is_file():
            parser.error(f"missing source: {source}")
    with tempfile.TemporaryDirectory(prefix="wcetac-collecting-consumer-") as temporary:
        workspace = Path(temporary)
        for source in sources:
            shutil.copy2(source, workspace / source.name)
        load_path = ["-Q", str(build), "WcetProof"]
        if (build / "polyhedra").is_dir():
            load_path += ["-Q", str(build / "polyhedra"), "WcetPolyhedra"]
        if (build / "menhirlib").is_dir():
            load_path += ["-R", str(build / "menhirlib"), "MenhirLib"]
        rocq = os.environ.get("WCETAC_ROCQ", "rocq")
        subprocess.run([rocq, "c"] + load_path + ["ExtractCfgClosure.v"], cwd=workspace, check=True)
        generated_text = (workspace / "cfg_closure.ml").read_text()
        forbidden = ["Queue.", "Hashtbl.", "potential_infer", "polynomial_search", "Cfg_bound_proposal", "let rec solve", "let rec mark"]
        found = [name for name in forbidden if name in generated_text]
        if found:
            raise RuntimeError(f"test producer leaked into consumer extraction: {found}")
        kernel_text = (workspace / "cfg_finite_kernel.ml").read_text()
        search_names = ["let order_check ", "let order_check_row ", "let order_covered ",
                        "let order_total_check ", "let cfg_finite_typed_check ",
                        "let cfg_finite_evidence ", "let check_flow ", "let flow_primal_ok ",
                        "let labelled_flow_edge_ok ", "let cfg_flow_binding_ok ",
                        "let cfg_finite_projection ", "let cfg_finite_dimensions "]
        if any(name in kernel_text for name in forbidden + search_names):
            raise RuntimeError("reference search leaked into finite checking kernel")
        subprocess.run(["ocamlfind", "ocamlopt", "-thread", "-package",
                        "zarith,rocq-runtime.kernel", "-linkpkg", "cfg_closure.mli", "cfg_closure.ml",
                        "cfg_bound_proposal.ml", "cfg_closure_demo.ml", "-o", "cfg-closure-demo"], cwd=workspace, check=True)
        result = subprocess.run([str(workspace / "cfg-closure-demo")], check=True, text=True, capture_output=True)
        generated = {name: hashlib.sha256((workspace / name).read_bytes()).hexdigest()
                     for name in ["cfg_closure.ml", "cfg_closure.mli", "cfg_finite_kernel.ml", "cfg-closure-demo"]}
    print(result.stdout, end="")
    if args.report:
        args.report.parent.mkdir(parents=True, exist_ok=True)
        report = {
            "scope": "Normalized CFG concrete successful-prefix coverage; progress, termination and timing pending",
            "passed": True,
            "output": result.stdout,
            "producer_search_excluded": True,
            "reference_value_coverage_search_excluded": True,
            "reference_cfg_annotation_list_lookup_excluded": True,
            "reference_dense_flow_check_excluded": True,
            "reference_timing_edge_list_lookup_excluded": True,
            "reference_projection_dimension_list_lookup_excluded": True,
            "source_sha256": {str(p): hashlib.sha256(p.read_bytes()).hexdigest()
                              for p in sources + [Path(__file__).resolve()]},
            "proof_sha256": {p.name: hashlib.sha256(p.read_bytes()).hexdigest() for p in proofs},
            "generated_sha256": generated,
        }
        args.report.write_text(json.dumps(report, indent=2) + "\n")


if __name__ == "__main__":
    main()
