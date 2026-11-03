#!/usr/bin/env python3
"""Regression witnesses for the compiled dependency boundary audit."""
import unittest
from proof_layers import check_boundaries, module_dependencies


class ProofLayersTests(unittest.TestCase):
    policy = {"version": 1, "boundaries": [{"name": "generic", "roots": ["Invariant"],
                                           "forbidden_prefixes": ["Machine"]}]}

    def test_transitive_machine_dependency_is_detected(self):
        graph = {"WcetProof.Invariant": {"WcetProof.Adapter"},
                 "WcetProof.Adapter": {"WcetProof.MachineCore"}, "WcetProof.MachineCore": set()}
        with self.assertRaisesRegex(ValueError, "Invariant -> WcetProof.Adapter -> WcetProof.MachineCore"):
            check_boundaries(graph, self.policy)

    def test_dependency_cycles_terminate_and_preserve_boundary(self):
        graph = {"WcetProof.Invariant": {"WcetProof.Adapter"},
                 "WcetProof.Adapter": {"WcetProof.Invariant"}}
        result = check_boundaries(graph, self.policy)
        self.assertEqual(result["boundaries"][0]["transitive_modules"], sorted(graph))

    def test_missing_root_or_dependency_cannot_pass(self):
        with self.assertRaisesRegex(ValueError, "missing proof-layer root"):
            check_boundaries({}, self.policy)
        with self.assertRaisesRegex(ValueError, "unaudited proof dependency"):
            check_boundaries({"WcetProof.Invariant": {"WcetProof.MachineMissing"}}, self.policy)

    def test_unused_imports_and_qualified_references_are_dependencies(self):
        glob = "\n".join(["FWcetProof.Invariant", "R1:2 WcetProof.Adapter <> <> lib",
                          "R3:4 WcetProof.Helper Scope result prf",
                          "R5:6 WcetProof.Invariant <> local def", "R7:8 Stdlib.Lists.List <> <> lib"])
        self.assertEqual(module_dependencies(glob, "WcetProof.Invariant"),
                         {"WcetProof.Adapter", "WcetProof.Helper"})

    def test_parser_vendor_edges_cannot_hide_unaudited_dependencies(self):
        dependencies = module_dependencies("R1:2 MenhirLib.Main Make parse_correct thm",
                                           "WcetProof.AssemblyParser")
        self.assertEqual(dependencies, {"MenhirLib.Main"})
        policy = {"version": 1, "boundaries": [{"name": "generic", "roots": ["Invariant"],
                                                 "forbidden_prefixes": ["MenhirLib."]}]}
        graph = {"WcetProof.Invariant": {"WcetProof.AssemblyParser"},
                 "WcetProof.AssemblyParser": dependencies, "MenhirLib.Main": set()}
        with self.assertRaisesRegex(ValueError, "prohibited dependency"):
            check_boundaries(graph, policy)


if __name__ == "__main__":
    unittest.main()
