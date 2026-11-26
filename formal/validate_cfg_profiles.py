#!/usr/bin/env python3
"""Re-extract and validate all exposed local/LR CFG profiles.

Run in the pinned switch after the proof build. GLPK is required for production;
the individual tests independently check evidence without an optimizer on PATH.
This complements build.py and the Haskell regression suite, not replaces them.
"""
from runtime_paths import runtime_source, runtime_sources
import argparse
import hashlib
import json
from pathlib import Path
import subprocess
import sys

ROOT = Path(__file__).resolve().parent


def file_hashes(paths, base):
    return {str(p.relative_to(base)): hashlib.sha256(p.read_bytes()).hexdigest()
            for p in sorted(set(paths)) if p.is_file()}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("wcetac", type=Path, help="built Haskell CLI")
    args = parser.parse_args()
    proofs, output, cli = (p.resolve() for p in (args.proofs, args.output, args.wcetac))
    if output == ROOT.parent or ROOT.parent in output.parents:
        parser.error("generated artifacts must be outside the checkout")
    if not cli.is_file():
        parser.error("missing Haskell CLI: " + str(cli))
    output.mkdir(parents=True, exist_ok=True)
    producer, lr = output / "producer", output / "lr"
    checker = lr / "lr-verify"
    steps = [
        ("local-producer", ROOT / "test_cfg_producer.py", proofs, producer),
        ("lr-consumer", ROOT / "test_lr_runtime.py", proofs, lr),
        ("lr-producer", ROOT / "test_cfg_lr_producer.py", producer, checker),
        ("memory-producer", ROOT / "test_memory_producer.py", producer, checker),
        ("register-source", ROOT / "test_cfg_source_producer.py", producer),
        ("memory-source", ROOT / "test_memory_source_producer.py", producer),
        ("lr-coverage", ROOT / "test_lr_coverage.py", producer, checker),
        ("count-calculation-work", ROOT / "test_count_calculation_work.py", proofs),
        ("consumer-work", ROOT / "test_consumer_work.py", proofs, producer),
        ("consumer-statistics", ROOT / "test_consumer_statistics.py", producer, checker),
        ("budget-scan-work", ROOT / "test_budget_scan_work.py", proofs),
        ("table-construction-work", ROOT / "test_table_construction_work.py", proofs),
        ("wire-consumer-packet-work", ROOT / "test_wire_consumer_packet_work.py", proofs),
        ("wire-input-work", ROOT / "test_wire_input_work.py", proofs),
        ("labelled-flow-work", ROOT / "test_labelled_flow_work.py", proofs),
        ("wire-binding-work", ROOT / "test_wire_binding_work.py", proofs),
        ("invariant-detailed-work", ROOT / "test_invariant_detailed_work.py", proofs),
        ("wire-memory-certificate-work", ROOT / "test_wire_memory_certificate_work.py", proofs),
        ("wire-cfg-certificate-work", ROOT / "test_wire_cfg_certificate_work.py", proofs),
        ("wire-pipeline-core-work", ROOT / "test_wire_pipeline_core_work.py", proofs),
        ("wire-pipeline-fields-work", ROOT / "test_wire_pipeline_fields_work.py", proofs),
        ("wire-cfg-value-work", ROOT / "test_wire_cfg_value_work.py", proofs),
        ("wire-cfg-tags-work", ROOT / "test_wire_cfg_tags_work.py", proofs),
        ("wire-cfg-count-work", ROOT / "test_wire_cfg_count_work.py", proofs),
        ("wire-count-work", ROOT / "test_wire_count_work.py", proofs),
        ("wire-flow-work", ROOT / "test_wire_flow_work.py", proofs),
        ("wire-scalar-work", ROOT / "test_wire_scalar_work.py", proofs),
        ("wire-parser-composition", ROOT / "test_wire_parser_composition.py", proofs),
        ("wire-parser-work", ROOT / "test_wire_parser_work.py", proofs),
        ("wire-decode-work", ROOT / "test_wire_decode_work.py", proofs),
        ("wire-integers", ROOT / "test_wire_integers.py", proofs),
        ("wire-words", ROOT / "test_wire_words.py", proofs),
        ("wire-size", ROOT / "test_wire_size.py", proofs),
        ("integer-lookup", ROOT / "test_integer_lookup.py", proofs),
        ("lookup-height", ROOT / "test_lookup_height.py", proofs),
        ("count-list-work", ROOT / "test_count_list_work.py", proofs),
        ("register-count-work", ROOT / "test_order_count_work.py", proofs),
        ("memory-count-work", ROOT / "test_memory_count_work.py", proofs),
        ("flow-work", ROOT / "test_flow_conversion_work.py", proofs),
        ("cli-dispatch", ROOT.parent / "scripts/check_cfg_cli.py", cli),
        ("cli-runtime", ROOT.parent / "scripts/check_cfg_runtime_cli.py", cli, producer, checker),
    ]
    report = {"scope": "extraction and exposed CFG profile integration",
              "passed": False, "proofs": str(proofs), "steps": [],
              "cli_sha256": hashlib.sha256(cli.read_bytes()).hexdigest()}
    # Include helper scripts, extraction directives and fixtures, not only the
    # top-level test. Record compiled proof inputs separately from source tests.
    source_paths = [*ROOT.glob("*.py"),
                    *runtime_sources(),
                    *(ROOT / "extraction").glob("*.v"), *(ROOT / "examples").rglob("*"),
                    ROOT.parent / "scripts/check_cfg_cli.py",
                    ROOT.parent / "scripts/check_cfg_runtime_cli.py"]
    proof_paths = list(proofs.rglob("*.vo"))
    if not proof_paths:
        parser.error("no compiled proof artifacts in " + str(proofs))
    report["source_inputs_sha256"] = file_hashes(source_paths, ROOT.parent)
    report["proof_artifacts_sha256"] = file_hashes(proof_paths, proofs)
    manifest = output / "profile-validation.json"

    def save():
        manifest.write_text(json.dumps(report, indent=2) + "\n")

    save()
    for name, script, *arguments in steps:
        command = [sys.executable, str(script), *map(str, arguments)]
        entry = {"name": name, "command": command,
                 "test_sha256": hashlib.sha256(script.read_bytes()).hexdigest(),
                 "status": "running", "log": str(output / (name + ".log"))}
        report["steps"].append(entry)
        save()
        print("Running " + name, flush=True)
        with Path(entry["log"]).open("w") as log:
            result = subprocess.run(command, cwd=ROOT.parent, stdout=log, stderr=subprocess.STDOUT)
        entry["returncode"] = result.returncode
        entry["status"] = "passed" if result.returncode == 0 else "failed"
        save()
        if result.returncode:
            print(Path(entry["log"]).read_text()[-8000:], file=sys.stderr)
            raise SystemExit(result.returncode)
    if (file_hashes(source_paths, ROOT.parent) != report["source_inputs_sha256"] or
            file_hashes(proof_paths, proofs) != report["proof_artifacts_sha256"] or
            hashlib.sha256(cli.read_bytes()).hexdigest() != report["cli_sha256"]):
        report["error"] = "validation inputs changed during the run"
        save()
        raise SystemExit(report["error"])
    report["passed"] = True
    report["executable_sha256"] = {
        str(p.relative_to(output)): hashlib.sha256(p.read_bytes()).hexdigest()
        for p in [*producer.glob("wcetac-*"), checker] if p.is_file()
    }
    save()
    print(f"All {len(steps)} profile validation stages passed: {manifest}")


if __name__ == "__main__":
    main()
