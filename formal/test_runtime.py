#!/usr/bin/env python3
"""Exercise the extracted component consumer through its decimal wire protocol.

These tests establish regression correspondence for decoding and extracted
component checks.  They do not claim that the supplied graphs are verified
translations of machine programs, or authorize a certified WCET result.
"""

from __future__ import annotations

import argparse
import copy
import dataclasses
import subprocess
import sys
import unittest
from pathlib import Path


Rational = tuple[int, int]


@dataclasses.dataclass
class Packet:
    theta: Rational = (0, 1)
    rho: Rational = (1, 1)
    nodes: int = 3
    dimensions: int = 1
    entries: list[int] = dataclasses.field(default_factory=lambda: [0])
    transitions: list[tuple[int, int, int]] = dataclasses.field(
        default_factory=lambda: [(0, 1, -1), (1, 2, 0)]
    )
    rows: list[list[int]] = dataclasses.field(default_factory=lambda: [[0], [0], [1]])
    bounds: list[int] = dataclasses.field(default_factory=lambda: [1])
    ranks: list[int] = dataclasses.field(default_factory=lambda: [1, 0, 0])
    projection: list[int] = dataclasses.field(default_factory=lambda: [0, 0, 1])
    vertices: int = 2
    entry: int = 0
    exit: int = 1
    edges: list[tuple[int, int, int, int]] = dataclasses.field(
        default_factory=lambda: [(0, 1, 1, 3)]
    )
    columns: list[int] = dataclasses.field(default_factory=lambda: [0])
    primal: list[Rational] = dataclasses.field(default_factory=lambda: [(1, 1)])
    potential: list[Rational] = dataclasses.field(default_factory=lambda: [(3, 1), (0, 1)])
    lower: list[Rational] = dataclasses.field(default_factory=lambda: [(0, 1)])
    upper: list[Rational] = dataclasses.field(default_factory=lambda: [(0, 1)])
    claimed: Rational = (3, 1)

    def tokens(self) -> tuple[list[int], dict[str, int]]:
        values: list[int] = []
        offsets: dict[str, int] = {}

        def put(name: str, *numbers: int) -> None:
            offsets[name] = len(values)
            values.extend(numbers)

        put("magic", 57434554)
        put("version", 2)
        put("theta", *self.theta)
        put("rho", *self.rho)
        put("nodes", self.nodes)
        put("dimensions", self.dimensions)
        put("entries_size", len(self.entries))
        for i, value in enumerate(self.entries):
            put(f"entry.{i}", value)
        put("transitions_size", len(self.transitions))
        for i, edge in enumerate(self.transitions):
            put(f"transition.{i}", *edge)
        for i, row in enumerate(self.rows):
            for j, value in enumerate(row):
                put(f"row.{i}.{j}", value)
        for i, value in enumerate(self.bounds):
            put(f"bound.{i}", value)
        for i, value in enumerate(self.ranks):
            put(f"rank.{i}", value)
        for i, value in enumerate(self.projection):
            put(f"projection.{i}", value)
        put("vertices", self.vertices)
        put("flow_entry", self.entry)
        put("flow_exit", self.exit)
        put("edges_size", len(self.edges))
        for i, edge in enumerate(self.edges):
            put(f"edge.{i}", *edge)
        for i, value in enumerate(self.columns):
            put(f"column.{i}", value)
        for name in ("primal", "potential", "lower", "upper"):
            for i, value in enumerate(getattr(self, name)):
                put(f"{name}.{i}", *value)
        put("claimed", *self.claimed)
        return values, offsets

    def encode(self) -> str:
        return " ".join(map(str, self.tokens()[0])) + "\n"


def diamond() -> Packet:
    return Packet(
        nodes=4,
        dimensions=4,
        transitions=[(0, 1, 0), (0, 2, 1), (1, 3, 2), (2, 3, 3)],
        rows=[[0, 0, 0, 0], [1, 0, 0, 0], [0, 1, 0, 0], [1, 1, 1, 1]],
        bounds=[1, 1, 1, 1],
        ranks=[0, 0, 0, 0],
        projection=[0, 1, 2, 3],
        vertices=4,
        exit=3,
        edges=[(0, 1, 1, 1), (0, 2, 1, 2), (1, 3, 1, 2), (2, 3, 1, 1)],
        columns=[0, 1, 2, 3],
        primal=[(1, 2)] * 4,
        potential=[(3, 1), (2, 1), (1, 1), (0, 1)],
        lower=[(0, 1)] * 4,
        upper=[(0, 1)] * 4,
    )


class ExtractedRuntimeTests(unittest.TestCase):
    executable: Path
    timeout: float
    require_work: bool
    statuses = ("LR_PARAMETERS", "COUNT", "CONTROL_PROGRESS", "COUNT_FLOW", "FLOW")

    def run_packet(self, data: Packet | str) -> tuple[int, dict[str, str], str]:
        payload = data.encode() if isinstance(data, Packet) else data
        completed = subprocess.run(
            [str(self.executable)],
            input=payload,
            text=True,
            capture_output=True,
            timeout=self.timeout,
            check=False,
        )
        combined = completed.stdout + completed.stderr
        self.assertNotIn("certified", combined.lower(), combined)
        self.assertNotIn("WCET=", combined, combined)
        fields: dict[str, str] = {}
        for line in completed.stdout.splitlines():
            if "=" in line:
                key, value = line.split("=", 1)
                self.assertNotIn(key, fields, combined)
                fields[key] = value
        return completed.returncode, fields, combined

    def assert_valid(self, packet: Packet) -> dict[str, str]:
        code, fields, output = self.run_packet(packet)
        self.assertEqual(code, 0, output)
        for name in self.statuses:
            self.assertEqual(fields.get(name), "OK", output)
        expected_work = {
            "COUNT_VISITS": packet.dimensions * (1 + packet.nodes + len(packet.transitions)),
            "CONTROL_VISITS": len(packet.transitions),
            "COUNT_FLOW_VISITS": packet.nodes + len(packet.entries) + len(packet.transitions),
            "FLOW_EDGE_VISITS": len(packet.edges),
        }
        for name, expected in expected_work.items():
            if self.require_work or name in fields:
                self.assertEqual(fields.get(name), str(expected), output)
        return fields

    def assert_invalid(self, packet: Packet | str, component: str | None = None) -> None:
        code, fields, output = self.run_packet(packet)
        self.assertEqual(code, 1, output)
        if component:
            self.assertEqual(fields.get(component), "INVALID", output)
        else:
            self.assertIn("INVALID COMPONENT ENCODING", output, output)

    def mutate_token(self, name: str, value: int, relative: int = 0) -> str:
        tokens, offsets = Packet().tokens()
        tokens[offsets[name] + relative] = value
        return " ".join(map(str, tokens)) + "\n"

    def test_valid_chain(self) -> None:
        self.assert_valid(Packet())

    def test_valid_fractional_diamond(self) -> None:
        self.assert_valid(diamond())

    def test_valid_column_permutation(self) -> None:
        packet = diamond()
        packet.columns = [2, 0, 3, 1]
        packet.primal = [(0, 1), (0, 1), (1, 1), (1, 1)]
        self.assert_valid(packet)

    def test_valid_nonleast_count_invariant(self) -> None:
        packet = Packet(rows=[[2], [3], [5]], bounds=[7], edges=[(0, 1, 7, 3)])
        self.assert_valid(packet)

    def test_work_independent_of_large_count_bounds(self) -> None:
        large = 2**100 + 1
        small = self.assert_valid(Packet())
        larger = self.assert_valid(Packet(
            rows=[[large], [large], [large + 1]], bounds=[large + 1], edges=[(0, 1, large + 1, 3)]
        ))
        for field in ("COUNT_VISITS", "CONTROL_VISITS", "COUNT_FLOW_VISITS", "FLOW_EDGE_VISITS"):
            self.assertEqual(small.get(field), larger.get(field))

    def test_valid_noncanonical_rationals(self) -> None:
        packet = Packet(primal=[(2, 2)], potential=[(6, 2), (0, 7)], claimed=(9, 3))
        self.assert_valid(packet)

    def test_valid_whitespace(self) -> None:
        text = " \t\n" + "\r\n\t".join(map(str, Packet().tokens()[0])) + "\t "
        code, fields, output = self.run_packet(text)
        self.assertEqual(code, 0, output)
        self.assertTrue(all(fields.get(name) == "OK" for name in self.statuses), output)

    def test_bad_version_and_magic(self) -> None:
        for name, value in (("magic", 1), ("version", 0), ("version", 1), ("version", 3)):
            with self.subTest(name=name, value=value):
                self.assert_invalid(self.mutate_token(name, value))

    def test_trailing_and_missing_tokens(self) -> None:
        self.assert_invalid(Packet().encode() + "42\n")
        self.assert_invalid(" ".join(Packet().encode().split()[:-1]))

    def test_noninteger_token(self) -> None:
        self.assert_invalid(Packet().encode().replace("57434554", "57434554x", 1))
        self.assert_invalid(Packet().encode() + "NaN")

    def test_bad_rational_denominators(self) -> None:
        for name in ("theta", "rho", "primal.0", "potential.0", "lower.0", "upper.0", "claimed"):
            for denominator in (0, -1):
                with self.subTest(name=name, denominator=denominator):
                    self.assert_invalid(self.mutate_token(name, denominator, 1))

    def test_negative_indices_and_dimensions(self) -> None:
        for name in ("nodes", "dimensions", "vertices", "edges_size", "column.0", "entry.0", "flow_entry", "projection.0"):
            with self.subTest(name=name):
                self.assert_invalid(self.mutate_token(name, -1))

    def test_oversized_dimensions_reject_without_allocation(self) -> None:
        for name in ("nodes", "dimensions", "entries_size", "transitions_size", "vertices", "edges_size"):
            with self.subTest(name=name):
                self.assert_invalid(self.mutate_token(name, 10**80))

    def test_invalid_flow_indices(self) -> None:
        self.assert_invalid(Packet(columns=[1]), "FLOW")
        self.assert_invalid(Packet(edges=[(0, 2, 1, 3)]), "FLOW")
        self.assert_invalid(Packet(entry=2), "FLOW")
        self.assert_invalid(Packet(entry=1), "FLOW")

    def test_huge_column_does_not_wrap(self) -> None:
        self.assert_invalid(Packet(columns=[2**63]), "FLOW")
        self.assert_invalid(Packet(columns=[2**128]), "FLOW")

    def test_duplicate_columns(self) -> None:
        packet = diamond()
        packet.columns = [0, 0, 2, 3]
        self.assert_invalid(packet, "FLOW")

    def test_count_bound_and_transition(self) -> None:
        self.assert_invalid(Packet(bounds=[0]), "COUNT")
        self.assert_invalid(Packet(rows=[[0], [0], [0]]), "COUNT")
        self.assert_invalid(Packet(transitions=[(0, 1, -1), (1, 2, 1)]), "COUNT")

    def test_count_flow_capacity_link(self) -> None:
        self.assert_invalid(Packet(bounds=[2]), "FLOW")
        self.assert_invalid(Packet(edges=[(0, 1, 2, 3)]), "FLOW")
        self.assert_invalid(Packet(dimensions=2, rows=[[0, 0], [0, 0], [1, 0]], bounds=[1, 1]), "FLOW")

    def test_count_flow_projection(self) -> None:
        # Each mutation leaves the independent count and LP checks valid.
        for projection in ([0, 1, 1], [0, 0, 0], [1, 1, 0], [0, 0, 2]):
            with self.subTest(projection=projection):
                packet = Packet(projection=projection)
                self.assert_invalid(packet, "COUNT_FLOW")
                _, fields, output = self.run_packet(packet)
                self.assertEqual(fields.get("COUNT"), "OK", output)
                self.assertEqual(fields.get("FLOW"), "OK", output)

    def test_count_flow_entry(self) -> None:
        self.assert_invalid(Packet(entries=[2]), "COUNT_FLOW")

    def test_huge_projection_does_not_wrap(self) -> None:
        for index in (2**63, 2**128):
            with self.subTest(index=index):
                self.assert_invalid(Packet(projection=[index, 0, 1]), "COUNT_FLOW")

    def test_counter_cannot_name_different_flow_edge(self) -> None:
        packet = Packet(
            dimensions=2, transitions=[(0, 1, -1), (1, 2, 1)],
            rows=[[0, 0], [0, 0], [0, 1]], bounds=[1, 1],
            edges=[(0, 1, 1, 3), (1, 0, 1, 0)], columns=[0, 1],
            primal=[(1, 1), (0, 1)], potential=[(0, 1), (0, 1)],
            lower=[(0, 1), (0, 1)], upper=[(3, 1), (0, 1)],
        )
        self.assert_invalid(packet, "COUNT_FLOW")
        _, fields, output = self.run_packet(packet)
        self.assertEqual(fields.get("COUNT"), "OK", output)
        self.assertEqual(fields.get("FLOW"), "OK", output)

    def test_projection_covers_every_transition(self) -> None:
        packet = Packet(
            transitions=[(0, 1, -1), (1, 2, 0), (0, 2, -1)],
        )
        self.assert_invalid(packet, "COUNT_FLOW")

    def test_epsilon_progress(self) -> None:
        self.assert_invalid(Packet(ranks=[0, 0, 0]), "CONTROL_PROGRESS")
        packet = Packet(transitions=[(0, 0, -1), (1, 2, 0)])
        self.assert_invalid(packet, "CONTROL_PROGRESS")

    def test_lr_parameters(self) -> None:
        for changes in ({"theta": (-1, 1)}, {"rho": (0, 1)}, {"rho": (-1, 1)}):
            with self.subTest(changes=changes):
                packet = dataclasses.replace(Packet(), **changes)
                self.assert_invalid(packet, "LR_PARAMETERS")

    def test_objective_cost_and_bound_disagreement(self) -> None:
        self.assert_invalid(Packet(claimed=(2, 1)), "FLOW")
        self.assert_invalid(Packet(edges=[(0, 1, 1, 4)]), "FLOW")
        self.assert_invalid(Packet(edges=[(0, 1, 1, -1)]), "FLOW")

    def test_invalid_dual_and_primal(self) -> None:
        self.assert_invalid(Packet(lower=[(-1, 1)]), "FLOW")
        self.assert_invalid(Packet(upper=[(-1, 1)]), "FLOW")
        self.assert_invalid(Packet(potential=[(2, 1), (0, 1)]), "FLOW")
        self.assert_invalid(Packet(primal=[(1, 2)]), "FLOW")
        self.assert_invalid(Packet(edges=[(0, 1, 0, 3)]), "FLOW")

    def test_exact_values_beyond_double_precision(self) -> None:
        value = 2**60 + 1
        packet = Packet(edges=[(0, 1, 1, value)], potential=[(value, 1), (0, 1)], claimed=(value, 1))
        self.assert_valid(packet)
        rounded = copy.deepcopy(packet)
        rounded.claimed = (2**60, 1)
        self.assert_invalid(rounded, "FLOW")

    def test_exact_fraction_below_double_spacing(self) -> None:
        packet = diamond()
        denominator = 2**60
        left, right = (denominator - 1, denominator), (1, denominator)
        packet.primal = [left, right, left, right]
        self.assert_valid(packet)
        packet.claimed = (3 * denominator - 1, denominator)
        self.assert_invalid(packet, "FLOW")

    def test_self_loop_balances_cancel(self) -> None:
        packet = Packet(
            dimensions=2, rows=[[0, 0], [0, 0], [1, 2]], bounds=[1, 2],
            edges=[(0, 1, 1, 3), (0, 0, 2, 4)], columns=[0, 1],
            primal=[(1, 1), (2, 1)], lower=[(0, 1), (0, 1)],
            upper=[(0, 1), (4, 1)], claimed=(11, 1),
        )
        self.assert_valid(packet)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("executable", type=Path, help="extracted wcetac-proof-components executable")
    parser.add_argument("--timeout", type=float, default=10.0, help="per-packet timeout in seconds")
    parser.add_argument("--allow-missing-work", action="store_true", help="support a development driver without visit counters")
    args = parser.parse_args()
    executable = args.executable.resolve()
    if not executable.is_file():
        parser.error(f"executable does not exist: {executable}")
    ExtractedRuntimeTests.executable = executable
    ExtractedRuntimeTests.timeout = args.timeout
    ExtractedRuntimeTests.require_work = not args.allow_missing_work
    suite = unittest.defaultTestLoader.loadTestsFromTestCase(ExtractedRuntimeTests)
    result = unittest.TextTestRunner(verbosity=2).run(suite)
    return 0 if result.wasSuccessful() else 1


if __name__ == "__main__":
    sys.exit(main())
