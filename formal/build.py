#!/usr/bin/env python3
"""Build and independently kernel-check the isolated formal development.

All generated artifacts stay outside the source tree.  The assumptions report
is produced by Rocq itself, rather than inferred from a text search.
"""
from __future__ import annotations

from runtime_paths import runtime_source
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import sys
from proof_layers import check_boundaries, module_dependencies
from menhir_generation import regenerate_assembly

ROOT = Path(__file__).resolve().parent


def installed_packages(text):
    match = re.search(r"^installed:\s*\[(.*?)\]", text, flags=re.M | re.S)
    if not match:
        raise ValueError("missing installed package set")
    return set(re.findall(r'"([^"\n]+)"', match.group(1)))


def proof_declaration(fields, source_bytes):
    """Recognize proof statements without losing .glob module scopes.

    Rocq 9.1 records Example as `def`, even when closed with Qed. Its .glob
    byte range points at the declared name; inspect the preceding declaration
    keyword to distinguish it from executable definitions. Character offsets
    would be incorrect for sources containing non-ASCII comments.
    """
    if len(fields) != 4:
        return False
    if fields[0] == "prf":
        return True
    if fields[0] != "def":
        return False
    start = int(fields[1].split(":", 1)[0])
    return re.search(
        rb"\b(?:Theorem|Lemma|Fact|Remark|Corollary|Proposition|Example)\s*$",
        source_bytes[:start],
    ) is not None


def run(argv, *, cwd, log, capture=False):
    print("+ " + shlex.join(map(str, argv)), flush=True)
    chunks = []
    with subprocess.Popen(list(map(str, argv)), cwd=cwd, text=True,
                          stdout=subprocess.PIPE, stderr=subprocess.STDOUT) as process:
        for line in process.stdout:
            chunks.append(line)
            # Long assumption audits must leave observable progress before
            # completion. Keep identical captured text for report parsing.
            log.write(line)
            log.flush()
            if not capture:
                print(line, end="", flush=True)
        code = process.wait()
    output = "".join(chunks)
    if code:
        if capture:
            print("\n".join(output.splitlines()[-80:]), flush=True)
        raise subprocess.CalledProcessError(code, argv, output=output)
    return output


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--build-dir", type=Path, default=Path("/tmp/wcetac-formal-build"))
    parser.add_argument("--clean", action="store_true")
    args = parser.parse_args()
    build = args.build_dir.resolve()
    if build == ROOT or ROOT in build.parents or build in ROOT.parents:
        parser.error("the build directory must be outside the formal source tree")
    marker = build / ".wcetac-formal-build"
    if args.clean:
        if marker.is_file():
            shutil.rmtree(build)
        elif build.exists():
            parser.error("refusing to remove an unmarked build directory")
        return
    prefix = os.environ.get("OPAM_SWITCH_PREFIX")
    if not prefix:
        parser.error("run through the isolated opam switch (see formal/README.md)")
    locked = installed_packages((ROOT / "dependencies.lock").read_text())
    installed = installed_packages((Path(prefix) / ".opam-switch" / "switch-state").read_text())
    missing = locked - installed
    if missing:
        parser.error("proof dependencies differ from the lock: " + ", ".join(sorted(missing)))
    if build.exists() and any(build.iterdir()) and not marker.is_file():
        parser.error("refusing to overwrite an unmarked nonempty build directory")
    build.mkdir(parents=True, exist_ok=True)
    marker.write_text("wcetac formal artifacts\n")
    shutil.copy2(ROOT / "dependencies.lock", build / "dependencies.lock")
    rocq = os.environ.get("WCETAC_ROCQ", "rocq")
    version = subprocess.check_output([rocq, "--print-version"], text=True).strip()
    if version.split()[0] != "9.1.1":
        parser.error("expected locked Rocq 9.1.1; got " + version)
    sources = sorted((ROOT / "theories").glob("*.v")) + sorted((ROOT / "tests").glob("*.v"))
    polyhedra_sources = sorted((ROOT / "vendor" / "coq-polyhedra").glob("*.v"))
    menhir_sources = sorted((ROOT / "vendor" / "coq-menhirlib").glob("*.v"))
    vendor_sources = polyhedra_sources + menhir_sources
    vendor_provenance = {}
    for directory in ["coq-polyhedra", "coq-menhirlib"]:
        provenance = json.loads((ROOT / "vendor" / directory / "provenance.json").read_text())
        vendor_provenance[directory] = provenance
        for name, record in provenance["files"].items():
            source = ROOT / "vendor" / directory / name
            if hashlib.sha256(source.read_bytes()).hexdigest() != record["adapted_sha256"]:
                parser.error("vendor source differs from recorded port: " + str(source))
    sources += vendor_sources
    copied = {p: Path("polyhedra") / p.name if p in polyhedra_sources else
                 Path("menhirlib") / p.name if p in menhir_sources else Path(p.name)
              for p in sources}
    logical = {p: ("WcetPolyhedra." if p in polyhedra_sources else
                  "MenhirLib." if p in menhir_sources else "WcetProof.") + p.stem
               for p in sources}
    load_path = ["-Q", ".", "WcetProof"]
    if polyhedra_sources:
        load_path += ["-Q", "polyhedra", "WcetPolyhedra"]
    if menhir_sources:
        load_path += ["-R", "menhirlib", "MenhirLib"]
    if not sources:
        parser.error("no theory sources")
    for source in sources:
        # This catches accidentally committed stubs; the kernel/assumptions
        # report remains the authoritative logical validation.
        text = source.read_text()
        uncommented = re.sub(r"\(\*.*?\*\)", "", text, flags=re.S)
        if re.search(r"\b(?:Admitted|admit|Axiom|Conjecture)\b", uncommented):
            parser.error("unproved project declaration in " + str(source))
        destination = build / copied[source]
        destination.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(source, destination)
    with (build / "build.log").open("w") as log:
        run([sys.executable, ROOT / "test_proof_layers.py"], cwd=build, log=log)
        parser_generation = regenerate_assembly(ROOT, build, run, log)
        ordered = run([rocq, "dep", "-sort"] + load_path +
                      [copied[p] for p in sources], cwd=build, log=log, capture=True).split()
        for source in ordered:
            run([rocq, "c"] + load_path + [source], cwd=build, log=log, capture=True)
        modules_by_file = {copied[p]: logical[p] for p in sources}
        modules = [modules_by_file[Path(p)] for p in ordered]
        checked = run([rocq, "check", "-silent"] + load_path + modules,
                      cwd=build, log=log, capture=True)
        (build / "kernel-check.log").write_text(checked)
        layer_graph = {
            logical[source]: module_dependencies(
                (build / copied[source].with_suffix(".glob")).read_text(), logical[source])
            for source in sources
        }
        layer_audit = check_boundaries(layer_graph, json.loads((ROOT / "proof_layers.json").read_text()))
        (build / "proof-layers.json").write_text(json.dumps(layer_audit, indent=2) + "\n")
        declarations = []
        functor_declarations = []
        signature_parameters = {}
        for source in sources:
            # .glob retains nested module scopes and includes regression
            # examples.  Textual declaration matching loses vendor scopes.
            source_bytes = (build / copied[source]).read_bytes()
            for line in (build / copied[source].with_suffix(".glob")).read_text().splitlines():
                fields = line.split()
                if fields and fields[0] == "ax":
                    if source not in menhir_sources or len(fields) != 4:
                        raise ValueError("project or vendored global axiom in " + str(source) + ": " + line)
                    member = fields[2] + "." + fields[3]
                    allowed = vendor_provenance["coq-menhirlib"]["module_signature_parameters"].get(source.name, [])
                    if member not in allowed:
                        raise ValueError("unapproved Menhir signature parameter: " + member)
                    signature_parameters.setdefault(source.name, []).append(member)
                if proof_declaration(fields, source_bytes):
                    _, _, scope, name = fields
                    qualified = ".".join(x for x in (logical[source], scope, name) if x != "<>")
                    if source in menhir_sources and scope in vendor_provenance["coq-menhirlib"]["functor_proof_scopes"].get(source.name, []):
                        functor_declarations.append(qualified)
                    else:
                        declarations.append(qualified)
        if signature_parameters != vendor_provenance["coq-menhirlib"]["module_signature_parameters"]:
            raise ValueError("Menhir module-signature inventory differs from provenance")
        (build / "functor-interfaces.json").write_text(json.dumps({
            "signature_parameters": signature_parameters,
            "kernel_checked_functor_statements": functor_declarations,
            "instantiated_parser_adapters": ["WcetProof.AssemblyParser." + name for name in
                                            ["safe", "document_correct"]],
        }, indent=2) + "\n")
        audit = "Require Import " + " ".join(modules) + ".\n"
        for name in declarations:
            audit += ("Check " + name + ".\n"
                      'Goal True. idtac "WCETAC_ASSUMPTIONS_BEGIN ' + name +
                      '". exact I. Qed.\nPrint Assumptions ' + name + '.\n'
                      'Goal True. idtac "WCETAC_ASSUMPTIONS_END". exact I. Qed.\n')
        (build / "Assumptions.v").write_text(audit)
        assumptions = run([rocq, "c"] + load_path + ["Assumptions.v"],
                          cwd=build, log=log, capture=True)
        (build / "assumptions.log").write_text(assumptions)
        allowed_assumptions = json.loads((ROOT / "assumptions.json").read_text())
        audited_assumptions = {}
        for name, body in re.findall(
                r"^WCETAC_ASSUMPTIONS_BEGIN (\S+)\n(.*?)^WCETAC_ASSUMPTIONS_END$",
                assumptions, flags=re.M | re.S):
            dependencies = sorted(set(re.findall(r"^(\S+)\s*:", body, flags=re.M)) - {"Axioms"})
            if not dependencies and "Closed under the global context" not in body:
                raise ValueError("unrecognized assumptions report for " + name)
            unexpected = set(dependencies) - set(allowed_assumptions["allowed"])
            if unexpected:
                raise ValueError("unapproved logical assumptions in " + name + ": " +
                                 ", ".join(sorted(unexpected)))
            audited_assumptions[name] = dependencies
        if set(audited_assumptions) != set(declarations):
            raise ValueError("incomplete theorem assumptions report")
        (build / "logical-assumptions.json").write_text(
            json.dumps(audited_assumptions, indent=2, sort_keys=True) + "\n")
        imports = {}
        for source in sources:
            for line in (build / copied[source].with_suffix(".glob")).read_text().splitlines():
                fields = line.split()
                if len(fields) != 5 or not fields[0].startswith("R"):
                    continue
                _, module, scope, name, kind = fields
                if module.startswith("WcetProof.") or kind not in {"thm", "prf", "def", "ax"}:
                    continue
                key = ".".join(x for x in (module, scope, name) if x != "<>")
                # Rocq .glob references through an imported module can omit
                # that module's scope.  Resolve our vendor's theorem names
                # against its compiled declarations, retaining the full name.
                if module.startswith("WcetPolyhedra.") and kind in {"thm", "prf"}:
                    candidates = [d for d in declarations
                                  if d.startswith(module + ".") and d.endswith("." + name)]
                    if key not in declarations and len(candidates) == 1:
                        key = candidates[0]
                imports.setdefault(key, {"kind": kind, "used_by": []})
                if module.startswith("MenhirLib.") and scope != "<>":
                    imports[key]["functor_member"] = True
                if source.stem not in imports[key]["used_by"]:
                    imports[key]["used_by"].append(source.stem)
        reuse = json.loads((ROOT / "reuse.json").read_text())
        libraries = {item["project"]: item for item in reuse["items"]}
        for name, entry in imports.items():
            library = ("MathComp" if name.startswith("mathcomp.") else
                       "Coq-Polyhedra" if name.startswith("WcetPolyhedra.") else
                       "Menhir" if name.startswith("MenhirLib.") else
                       "Rocq and Stdlib")
            metadata = libraries[library]
            entry.update(library=library, revision=metadata["revision"],
                         license=metadata["license"], reuse=metadata["reuse"],
                         adapter_modules=entry["used_by"])
        imported_theorems = [name for name, entry in imports.items()
                             if entry["kind"] in {"thm", "prf"} and not entry.get("functor_member")]
        parser_adapters = ["WcetProof.AssemblyParser." + name for name in
                           ["safe", "document_correct"]]
        import_audit = "Require Import " + " ".join(modules) + ".\n"
        for name in imported_theorems + parser_adapters:
            import_audit += ('Goal True. idtac "WCETAC_IMPORT_BEGIN ' + name +
                             '". exact I. Qed.\nCheck ' + name + '.\n'
                             'Goal True. idtac "WCETAC_IMPORT_END". exact I. Qed.\n')
        (build / "ImportedTheorems.v").write_text(import_audit)
        imported_types = run([rocq, "c"] + load_path + ["ImportedTheorems.v"],
                             cwd=build, log=log, capture=True)
        (build / "imported-theorems.log").write_text(imported_types)
        adapter_types = {}
        for name, body in re.findall(
                r"^WCETAC_IMPORT_BEGIN (\S+)\n(.*?)^WCETAC_IMPORT_END$",
                imported_types, flags=re.M | re.S):
            if name in parser_adapters:
                adapter_types[name] = body.strip()
            else:
                imports[name]["type_and_hypotheses"] = body.strip()
        if any("type_and_hypotheses" not in imports[name] for name in imported_theorems):
            raise ValueError("incomplete imported theorem inventory")
        if set(adapter_types) != set(parser_adapters):
            raise ValueError("incomplete instantiated Menhir adapter inventory")
        for entry in imports.values():
            if entry.get("functor_member") and entry["kind"] in {"thm", "prf"}:
                entry["type_and_hypotheses"] = "Functor-scoped theorem: its module parameters are instantiated by the checked assembly parser; see adapter theorem types."
                entry["instantiated_adapter_theorems"] = adapter_types
        (build / "imported-references.json").write_text(
            json.dumps(imports, indent=2, sort_keys=True) + "\n")
        extraction = ROOT / "extraction" / "Extract.v"
        if extraction.is_file():
            shutil.copy2(extraction, build / "Extract.v")
            run([rocq, "c"] + load_path + ["Extract.v"], cwd=build, log=log)
            shutil.copy2(runtime_source('driver.ml'), build / "driver.ml")
            run(["ocamlfind", "ocamlopt", "-thread", "-package", "zarith,rocq-runtime.kernel", "-linkpkg",
                 "kernel.mli", "kernel.ml", "driver.ml", "-o", "wcetac-proof-components"],
                cwd=build, log=log)
            run([sys.executable, ROOT / "test_runtime.py", build / "wcetac-proof-components"],
                cwd=build, log=log)
        # Independent typed input decoding is extracted separately. Passing
        # this transport test does not promote the component WCET consumer.
        run([sys.executable, ROOT / "test_numeric_input.py", build,
             "--report", build / "numeric-input-extraction.json"], cwd=build, log=log)
        # Preserve the finite typed reference harness and exercise the complete
        # byte/indexed route separately with fresh untrusted production files.
        run([sys.executable, ROOT / "test_cfg_closure.py", build,
             "--report", build / "cfg-closure-tests.json"], cwd=ROOT, log=log)
        # Memory coverage is checked independently of WCET profile promotion.
        run([sys.executable, ROOT / "test_memory_values.py", build], cwd=ROOT, log=log)
        run([sys.executable, ROOT / "test_collecting.py", build,
             "--report", build / "collecting-extraction.json"], cwd=build, log=log)
        run([sys.executable, ROOT / "test_collecting_consumer.py", build,
             "--report", build / "collecting-consumer-extraction.json"], cwd=build, log=log)
        run([sys.executable, ROOT / "test_assembly_consumer.py", build,
             "--report", build / "assembly-consumer-extraction.json"], cwd=build, log=log)
        run([sys.executable, ROOT / "test_assembly_values.py", build,
             "--report", build / "assembly-values-extraction.json"], cwd=build, log=log)
        run([sys.executable, ROOT / "test_assembly_potential.py", build,
             "--report", build / "assembly-potential-extraction.json"], cwd=build, log=log)
        run([sys.executable, ROOT / "test_assembly_order.py", build,
             "--report", build / "assembly-order-extraction.json"], cwd=build, log=log)
        run([sys.executable, ROOT / "test_assembly_order_source.py", build,
             "--report", build / "assembly-order-source-extraction.json"], cwd=build, log=log)
        run([sys.executable, ROOT / "test_assembly_product.py", build,
             "--report", build / "assembly-product-extraction.json"], cwd=build, log=log)
        run([sys.executable, ROOT / "test_assembly_polynomial.py", build,
             "--report", build / "assembly-polynomial-extraction.json"], cwd=build, log=log)
        # Independently test structural and invocation accounting components.
        for test in ["test_budget_scan_work.py", "test_table_construction_work.py", "test_wire_consumer_packet_work.py", "test_wire_input_work.py", "test_labelled_flow_work.py", "test_wire_binding_work.py", "test_invariant_detailed_work.py", "test_wire_memory_certificate_work.py", "test_wire_cfg_certificate_work.py", "test_wire_pipeline_core_work.py", "test_wire_pipeline_fields_work.py", "test_wire_cfg_value_work.py", "test_wire_cfg_tags_work.py", "test_wire_cfg_count_work.py", "test_wire_count_work.py", "test_wire_flow_work.py", "test_wire_scalar_work.py", "test_wire_parser_composition.py", "test_wire_parser_work.py", "test_wire_decode_work.py", "test_wire_integers.py", "test_wire_words.py", "test_count_list_work.py", "test_count_calculation_work.py", "test_lookup_height.py", "test_order_count_work.py",
                     "test_memory_count_work.py"]:
            run([sys.executable, ROOT / test, build], cwd=ROOT, log=log)
        manifest = {
            "rocq": version, "kernel_checked": True,
            "dependencies": sorted(locked),
            "dependency_lock_sha256": hashlib.sha256((build / "dependencies.lock").read_bytes()).hexdigest(),
            "project_theorems": [d for d in declarations if d.startswith("WcetProof.")],
            "vendor_theorems": [d for d in declarations if d.startswith(("WcetPolyhedra.", "MenhirLib."))],
            "vendor_functor_statements": functor_declarations,
            "menhir_signature_parameters": signature_parameters,
            "parser_generation": parser_generation,
            "source_sha256": {str(p.relative_to(ROOT)): hashlib.sha256((build / copied[p]).read_bytes()).hexdigest()
                              for p in sources},
            "scope": "format-3 collecting numeric and assembly byte/indexed consumers, with a verified soundness-only assembly parser and separate reference components; inspect COLLECTING_PROFILE.md for model and migration limits",
            "assumption_policy_sha256": hashlib.sha256((ROOT / "assumptions.json").read_bytes()).hexdigest(),
            "tooling_sha256": {name: hashlib.sha256((ROOT / name).read_bytes()).hexdigest()
                               for name in ["build.py", "runtime_paths.py", "bootstrap.py", "test_runtime.py", "reuse.json",
                                            "test_consumer_work.py", "test_consumer_statistics.py", "test_budget_scan_work.py", "test_table_construction_work.py", "test_wire_consumer_packet_work.py", "test_wire_input_work.py", "test_labelled_flow_work.py", "test_wire_binding_work.py", "test_invariant_detailed_work.py", "test_wire_memory_certificate_work.py", "test_wire_cfg_certificate_work.py", "test_wire_pipeline_core_work.py", "test_wire_pipeline_fields_work.py", "test_wire_cfg_value_work.py", "test_wire_cfg_tags_work.py", "test_wire_cfg_count_work.py", "test_wire_count_work.py", "test_wire_flow_work.py", "test_wire_scalar_work.py", "test_wire_parser_composition.py", "test_wire_parser_work.py", "test_wire_decode_work.py", "test_wire_integers.py", "test_wire_words.py", "test_count_list_work.py", "test_count_calculation_work.py", "test_lookup_height.py", "test_order_count_work.py", "test_memory_count_work.py",
                                            "proof_layers.py", "proof_layers.json", "test_proof_layers.py",
                                            "test_numeric_input.py", "extraction/ExtractNumericInput.v",
                                            "test_memory_values.py", "extraction/ExtractMemoryValueTests.v",
                                            "../ocaml/tests/memory_value_tests.ml",
                                            "../ocaml/tests/numeric_input_tests.ml",
                                            "test_assembly_capacity.py", "extraction/ExtractAssemblyCapacity.v",
                                            "../ocaml/tests/assembly_capacity_tests.ml",
                                            "test_assembly_timing.py", "extraction/ExtractAssemblyTiming.v",
                                            "../ocaml/tests/assembly_timing_tests.ml",
                                            "test_cfg_closure.py", "extraction/ExtractCfgClosure.v", "../ocaml/producer/cfg_closure_demo.ml",
                                            "test_collecting.py", "extraction/ExtractCollecting.v",
                                            "../ocaml/tests/collecting_tests.ml",
                                            "test_collecting_consumer.py", "extraction/ExtractCollectingConsumer.v",
                                            "../ocaml/consumer/collecting_driver.ml", "../ocaml/producer/collecting_producer.ml",
                                            "../ocaml/producer/collecting_producer_core.ml",
                                            "test_assembly_consumer.py", "extraction/ExtractAssemblyConsumer.v",
                                            "../ocaml/consumer/assembly_driver.ml", "../ocaml/producer/assembly_producer.ml",
                                            "test_assembly_values.py", "extraction/ExtractAssemblyValues.v",
                                            "../ocaml/producer/assembly_values_driver.ml",
                                            "test_assembly_potential.py", "extraction/ExtractAssemblyPotential.v",
                                            "../ocaml/producer/assembly_potential_driver.ml", "../ocaml/tests/assembly_potential_checker_tests.ml",
                                            "test_assembly_order.py", "extraction/ExtractAssemblyOrder.v",
                                            "../ocaml/tests/assembly_order_checker_tests.ml",
                                            "test_assembly_polynomial.py", "extraction/ExtractAssemblyPolynomial.v", "../ocaml/tests/assembly_polynomial_tests.ml", "../ocaml/tests/assembly_polynomial_dense_tests.ml", "../ocaml/tests/assembly_polynomial_reflected_tests.ml", "../ocaml/producer/assembly_polynomial_search.ml", "../ocaml/tests/assembly_polynomial_search_tests.ml", "../ocaml/producer/polynomial_template_solver.py", "extraction/ExtractAssemblyPolynomialValues.v", "../ocaml/producer/assembly_polynomial_solver.ml", "../ocaml/producer/assembly_polynomial_driver.ml", "../ocaml/shared/assembly_polynomial_evidence.ml", "../ocaml/consumer/assembly_polynomial_verify.ml", "../ocaml/tests/assembly_polynomial_evidence_mutations.ml", "test_polynomial_evidence.py", "../examples/assembly-counts/check-polynomial.py", "../examples/assembly-counts/nested-input.s",
                                            "test_assembly_product.py", "extraction/ExtractAssemblyProduct.v", "../ocaml/consumer/assembly_product_driver.ml",
                                            "test_assembly_order_source.py", "extraction/ExtractAssemblyOrderSource.v",
                                            "../ocaml/producer/assembly_order_source_driver.ml", "../ocaml/tests/assembly_order_source_checker_tests.ml",
                                            "../ocaml/producer/assembly_order_search.ml", "../ocaml/tests/assembly_order_search_tests.ml",
                                            "../ocaml/shared/assembly_order_evidence.ml", "../ocaml/consumer/assembly_order_verify.ml", "test_assembly_order_evidence.py",
                                            "vendor/coq-polyhedra/provenance.json",
                                            "vendor/coq-menhirlib/provenance.json", "menhir_generation.py",
                                            "grammar/AssemblyParser.vy", "notices/index.json"]},
            "logical_assumptions": sorted({a for dependencies in audited_assumptions.values()
                                            for a in dependencies}),
        }
        if extraction.is_file():
            manifest["extraction_sha256"] = {
                name: hashlib.sha256((build / name).read_bytes()).hexdigest()
                for name in ["Extract.v", "kernel.ml", "kernel.mli", "driver.ml", "wcetac-proof-components"]
            }
        (build / "validation.json").write_text(json.dumps(manifest, indent=2) + "\n")
        print(f"Kernel checked {len(sources)} modules and audited {len(declarations)} statements.")
        print(f"Evidence: {build / 'validation.json'}")


if __name__ == "__main__":
    main()
