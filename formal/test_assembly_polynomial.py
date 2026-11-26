#!/usr/bin/env python3
"""Extract the general polynomial evidence checker and run independent fixtures."""
from runtime_paths import runtime_source
import argparse
import json
import os
import re
from pathlib import Path
import shutil
import subprocess

ROOT = Path(__file__).resolve().parent

def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('build_dir', type=Path)
    parser.add_argument('--report', type=Path)
    args = parser.parse_args()
    build = args.build_dir.resolve()
    work = build / 'assembly-polynomial-runtime'
    if work == ROOT or ROOT in work.parents:
        parser.error('build must be external to formal sources')
    work.mkdir(parents=True, exist_ok=True)
    for source in [ROOT/'extraction/ExtractAssemblyPolynomial.v', runtime_source('assembly_polynomial_tests.ml'), runtime_source('assembly_polynomial_dense_tests.ml'), runtime_source('assembly_polynomial_reflected_tests.ml'), runtime_source('assembly_polynomial_search.ml'), runtime_source('assembly_polynomial_search_tests.ml'), runtime_source('polynomial_template_solver.py'), ROOT/'extraction/ExtractAssemblyPolynomialValues.v', runtime_source('assembly_polynomial_solver.ml'), runtime_source('assembly_polynomial_driver.ml'), runtime_source('assembly_polynomial_evidence.ml'), runtime_source('assembly_polynomial_verify.ml'), runtime_source('assembly_polynomial_evidence_mutations.ml')]:
        shutil.copy2(source, work/source.name)
    subprocess.run([os.environ.get('WCETAC_ROCQ', 'rocq'), 'c', '-Q', str(build), 'WcetProof',
                    '-R', str(build/'menhirlib'), 'MenhirLib', 'ExtractAssemblyPolynomial.v'], cwd=work, check=True)
    extracted = (work/'assembly_polynomial.ml').read_text()
    # Audit the reachable extracted calls, not the file as a whole: the file
    # deliberately also exports the slow reference checker.
    definitions = {}
    call_source = re.sub(r'\(\*.*?\*\)', '', extracted, flags=re.S)
    starts = list(re.finditer(r'^let (?:rec )?([a-z][A-Za-z0-9_]*)\b', call_source, re.M))
    for i, match in enumerate(starts):
        end = starts[i+1].start() if i+1 < len(starts) else len(call_source)
        definitions[match.group(1)] = set(re.findall(r'\b[a-z][A-Za-z0-9_]*\b', call_source[match.end():end]))
    reachable, pending = set(), ['polynomial_dense_source']
    while pending:
        name = pending.pop()
        if name in reachable: continue
        reachable.add(name)
        pending.extend(definitions.get(name, set()) & definitions.keys())
    for forbidden in ['order_code_image', 'polynomial_at', 'polynomial_edge_witness',
                      'potential_offset', 'order_check', 'dense_spec']:
        assert forbidden not in reachable, ('dense route calls reference search', forbidden)
    for forbidden in ['order_value_iterate', 'order_value_expand', 'affine_candidates', 'order_infer', 'Assembly_polynomial_search', 'glp_intopt']:
        assert forbidden not in extracted, forbidden
    subprocess.run(['ocamlfind', 'ocamlopt', '-thread', '-package', 'zarith,rocq-runtime.kernel', '-linkpkg',
                    'assembly_polynomial.mli', 'assembly_polynomial.ml', 'assembly_polynomial_dense_tests.ml',
                    '-o', 'assembly-polynomial-dense-tests'], cwd=work, check=True)
    dense = subprocess.run([str(work/'assembly-polynomial-dense-tests')], text=True,
                           capture_output=True, timeout=30, check=True)
    print(dense.stdout, end='')
    assert '12 dense lookup extraction checks passed' in dense.stdout
    subprocess.run(['ocamlfind', 'ocamlopt', '-thread', '-package', 'zarith,rocq-runtime.kernel', '-linkpkg',
                    'assembly_polynomial.mli', 'assembly_polynomial.ml', 'assembly_polynomial_tests.ml',
                    '-o', 'assembly-polynomial-tests'], cwd=work, check=True)
    run = subprocess.run([str(work/'assembly-polynomial-tests')], text=True, capture_output=True, timeout=30, check=True)
    print(run.stdout, end='')
    assert '17 polynomial extraction checks passed' in run.stdout
    subprocess.run(['ocamlfind', 'ocamlopt', '-thread', '-package', 'zarith,rocq-runtime.kernel', '-linkpkg',
                    'assembly_polynomial.mli', 'assembly_polynomial.ml', 'assembly_polynomial_reflected_tests.ml',
                    '-o', 'assembly-polynomial-reflected-tests'], cwd=work, check=True)
    reflected = subprocess.run([str(work/'assembly-polynomial-reflected-tests')], text=True,
                               capture_output=True, timeout=30, check=True)
    print(reflected.stdout, end='')
    assert '19 reflected polynomial extraction checks passed' in reflected.stdout
    subprocess.run(['ocamlfind', 'ocamlopt', '-thread', '-package', 'zarith,rocq-runtime.kernel', '-linkpkg',
                    'assembly_polynomial.cmx', 'assembly_polynomial_search.ml', 'assembly_polynomial_solver.ml',
                    'assembly_polynomial_reflected_tests.ml', 'assembly_polynomial_search_tests.ml',
                    '-o', 'assembly-polynomial-search-tests'], cwd=work, check=True)
    inferred = subprocess.run([str(work/'assembly-polynomial-search-tests'),
                               str(work/'polynomial_template_solver.py')], text=True,
                              capture_output=True, timeout=90, check=True)
    print(inferred.stdout, end='')
    assert '11 polynomial inference checks passed' in inferred.stdout
    subprocess.run([os.environ.get('WCETAC_ROCQ', 'rocq'), 'c', '-Q', str(build), 'WcetProof',
                    '-R', str(build/'menhirlib'), 'MenhirLib', 'ExtractAssemblyPolynomialValues.v'], cwd=work, check=True)
    executable = work/'wcetac-assembly-polynomial-counts'
    subprocess.run(['ocamlfind', 'ocamlopt', '-thread', '-package', 'zarith,rocq-runtime.kernel', '-linkpkg',
                    'assembly_polynomial_values.mli', 'assembly_polynomial_values.ml',
                    'assembly_polynomial.cmx', 'assembly_polynomial_search.cmx',
                    'assembly_polynomial_solver.cmx', 'assembly_polynomial_evidence.ml', 'assembly_polynomial_driver.ml',
                    '-o', str(executable)], cwd=work, check=True)
    subprocess.run(['python3', str(ROOT.parent/'examples/assembly-counts/check-polynomial.py'),
                    '--executable', str(executable), '--solver', str(work/'polynomial_template_solver.py')],
                   check=True, timeout=120)
    verifier = work/'wcetac-assembly-polynomial-verify'
    subprocess.run(['ocamlfind', 'ocamlopt', '-thread', '-package', 'zarith,rocq-runtime.kernel', '-linkpkg',
                    'assembly_polynomial.cmx', 'assembly_polynomial_evidence.cmx',
                    'assembly_polynomial_verify.ml', '-o', str(verifier)], cwd=work, check=True)
    symbols = subprocess.run(['nm', str(verifier)], capture_output=True, text=True, check=True).stdout
    for forbidden in ['camlAssembly_polynomial_search', 'camlAssembly_polynomial_values',
                      'camlAssembly_polynomial_solver', 'glp_intopt']:
        assert forbidden not in symbols, forbidden
    mutator = work/'polynomial-evidence-mutations'
    subprocess.run(['ocamlfind', 'ocamlopt', '-thread', '-package', 'zarith,rocq-runtime.kernel', '-linkpkg',
                    'assembly_polynomial.cmx', 'assembly_polynomial_evidence.cmx',
                    'assembly_polynomial_evidence_mutations.ml', '-o', str(mutator)], cwd=work, check=True)
    subprocess.run(['python3', str(ROOT/'test_polynomial_evidence.py'), str(executable), str(verifier),
                    str(work/'polynomial_template_solver.py'), str(mutator)], check=True, timeout=120)
    if args.report:
        args.report.write_text(json.dumps({'passed': True, 'checks': 112,
            'scope': '59 extracted checker/inference, 12 source CLI and 41 evidence transport/indexing tests; separate value stabilization and progress'}, indent=2)+'\n')

if __name__ == '__main__':
    main()
