"""Build-time locations of maintained OCaml sources (never extracted kernels)."""
from pathlib import Path
ROOT = Path(__file__).resolve().parents[1]
OCAML = ROOT / "ocaml"
SOURCE_DIRS = {'assembly_capacity_tests.ml': 'tests',
 'assembly_driver.ml': 'consumer',
 'assembly_order_checker_tests.ml': 'tests',
 'assembly_order_evidence.ml': 'shared',
 'assembly_order_search.ml': 'producer',
 'assembly_order_search_tests.ml': 'tests',
 'assembly_order_source_checker_tests.ml': 'tests',
 'assembly_order_source_driver.ml': 'producer',
 'assembly_order_verify.ml': 'consumer',
 'assembly_polynomial_dense_tests.ml': 'tests',
 'assembly_polynomial_driver.ml': 'producer',
 'assembly_polynomial_evidence.ml': 'shared',
 'assembly_polynomial_evidence_mutations.ml': 'tests',
 'assembly_polynomial_reflected_tests.ml': 'tests',
 'assembly_polynomial_search.ml': 'producer',
 'assembly_polynomial_search_tests.ml': 'tests',
 'assembly_polynomial_solver.ml': 'producer',
 'assembly_polynomial_tests.ml': 'tests',
 'assembly_polynomial_verify.ml': 'consumer',
 'assembly_potential_checker_tests.ml': 'tests',
 'assembly_potential_driver.ml': 'producer',
 'assembly_producer.ml': 'producer',
 'assembly_product_driver.ml': 'consumer',
 'assembly_timing_tests.ml': 'tests',
 'assembly_values_driver.ml': 'producer',
 'cfg_bound_proposal.ml': 'producer',
 'cfg_closure_demo.ml': 'producer',
 'cfg_glpk.py': 'producer',
 'cfg_producer.ml': 'producer',
 'cfg_producer_common.ml': 'shared',
 'cfg_source_verify.ml': 'consumer',
 'cfg_verify.ml': 'consumer',
 'collecting_driver.ml': 'consumer',
 'collecting_producer.ml': 'producer',
 'collecting_producer_core.ml': 'producer',
 'collecting_tests.ml': 'tests',
 'driver.ml': 'consumer',
 'helper_tests.ml': 'tests',
 'lr_verify.ml': 'consumer',
 'memory_producer.ml': 'producer',
 'memory_source_verify.ml': 'consumer',
 'memory_value_tests.ml': 'tests',
 'memory_verify.ml': 'consumer',
 'numeric_input_tests.ml': 'tests',
 'polynomial_template_solver.py': 'producer'}

def runtime_source(name):
    return OCAML / SOURCE_DIRS[name] / name

def runtime_sources():
    return [runtime_source(name) for name in sorted(SOURCE_DIRS)]
