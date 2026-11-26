#!/usr/bin/env python3
"""Extract, build, generate fresh evidence and independently check numeric files.

No Haskell or optimizer is linked to the consumer. The separate untrusted
producer explores the supported straight-line profile and emits format 3.
Malformed files, independent-input mismatches and resource failures are tested
at the actual executable boundary. All generated files stay in the build tree.
"""
from runtime_paths import runtime_source
import argparse
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess

ROOT = Path(__file__).resolve().parent


def tokens_file(path, tokens):
    path.write_text(" ".join(map(str, tokens)) + "\n")


def program_tokens(instructions, entry=0):
    return [57435050, 1, entry, len(instructions)] + [
        token for instruction in instructions for token in [len(instruction), *instruction]]


def model_tokens(delay=(3, 2), capacity=4, interval=(-10, 10)):
    return [57435052, 1, 1, capacity, *delay, *interval * 16]


class CertificateLayout:
    """Test-only offsets for targeted corruptions, never used by the checker."""
    def __init__(self, tokens):
        self.tokens = tokens
        self.at = 3
        self.locations = {}
        self.vector(1)  # independent program binding
        self.vector(1)  # independent model binding
        self.locations["entry"] = self.at
        self.at += 1
        self.count = self.take()
        self.annotations = []
        for _ in range(self.count):
            nregs = self.take()
            register_offset = self.at
            registers = [tokens[self.at + 2*i:self.at + 2*i + 2] for i in range(nregs)]
            self.at += 2 * nregs
            pc = self.take()
            slots = []
            for _ in range(3):
                tag = self.take()
                slots.append(tag)
                if tag == 2:
                    self.at += 4  # serial,address,sequential-PC,phase
                    self.vector(2)
                    self.vector(3)
                    self.vector(2)
                elif tag not in (0, 1):
                    raise ValueError("unexpected slot tag")
            issued = self.take()
            self.at += 1
            self.vector(2)
            self.locations.setdefault("clock_denominator", self.at + 1)
            self.at += 2
            self.annotations.append({"registers": registers, "register_offset": register_offset,
                                     "pc": pc, "slots": slots, "issued": issued})
        for _ in range(self.count):
            n = self.take()
            if n:
                self.locations.setdefault("coverage", self.at)
            self.at += n
        for _ in range(self.count):
            n = self.take()
            if n:
                self.locations.setdefault("edge_reference", self.at)
            self.at += n
        self.locations["count_nodes"] = self.at
        self.at += 2
        self.vector(1)
        self.vector(3)
        rows = self.take()
        for _ in range(rows):
            self.vector(1)
        self.vector(1)
        self.locations["flow_vertices"] = self.at
        self.at += 3
        self.edge_count = self.take()
        if self.edge_count:
            self.locations["flow_capacity"] = self.at + 2
            self.locations["flow_cost"] = self.at + 3
        self.at += 4 * self.edge_count
        for key, width in [("columns", 1), ("primal", 2), ("potential", 2),
                           ("lower", 2), ("upper", 2)]:
            n = self.take()
            self.locations[key] = self.at
            self.at += n * width
        self.locations["bound"] = self.at
        self.at += 2
        self.locations["projection"] = self.at + 1
        self.vector(1)
        if self.at != len(tokens):
            raise ValueError("certificate layout mismatch")

    def take(self):
        n = self.tokens[self.at]
        self.at += 1
        return n

    def vector(self, width):
        count = self.take()
        self.at += width * count


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("build_dir", type=Path)
    parser.add_argument("--output-dir", type=Path)
    parser.add_argument("--report", type=Path)
    args = parser.parse_args()
    build = args.build_dir.resolve()
    workspace = (args.output_dir or build / "collecting-runtime").resolve()
    if workspace == ROOT or ROOT in workspace.parents:
        parser.error("runtime artifacts must stay outside formal sources")
    workspace.mkdir(parents=True, exist_ok=True)
    sources = [ROOT / "extraction/ExtractCollectingConsumer.v",
               runtime_source('collecting_driver.ml'), runtime_source('collecting_producer.ml'),
               runtime_source('collecting_producer_core.ml')]
    for source in sources:
        shutil.copy2(source, workspace / source.name)
    load = ["-Q", str(build), "WcetProof", "-Q", str(build / "polyhedra"), "WcetPolyhedra"]
    subprocess.run([os.environ.get("WCETAC_ROCQ", "rocq"), "c", *load,
                    "ExtractCollectingConsumer.v"], cwd=workspace, check=True)
    generated = (workspace / "collecting_consumer.ml").read_text()
    forbidden = ["invariant_test_expand", "invariant_test_find_reference", "glp_simplex",
                 "collecting_test_finite_certificate", "Sys.command", "Unix.create_process"]
    if any(name in generated for name in forbidden):
        raise RuntimeError("producer/test/runtime search leaked into kernel extraction")
    common = ["ocamlfind", "ocamlopt", "-thread", "-package", "zarith,rocq-runtime.kernel",
              "-linkpkg", "collecting_consumer.mli", "collecting_consumer.ml"]
    checker = workspace / "wcetac-collecting-checker"
    producer = workspace / "wcetac-collecting-producer"
    subprocess.run([*common, "collecting_driver.ml", "-o", str(checker)], cwd=workspace, check=True)
    subprocess.run([*common[:-2], "-open", "Collecting_consumer", "-c", "collecting_producer_core.ml"],
                   cwd=workspace, check=True)
    subprocess.run([*common[:-2], "collecting_consumer.cmx", "collecting_producer_core.cmx",
                    "collecting_producer.ml", "-o", str(producer)], cwd=workspace, check=True)
    records = []

    def check(name, p, m, c, expected):
        result = subprocess.run([str(checker), str(p), str(m), str(c)],
                                text=True, capture_output=True, timeout=90)
        fields = dict(line.split("=", 1) for line in result.stdout.splitlines() if "=" in line)
        code = {"Accepted": 0, "InvalidEvidence": 1, "Unknown": 2}[expected]
        if result.returncode != code or fields.get("CHECK_RESULT") != expected:
            raise AssertionError((name, result.returncode, result.stdout, result.stderr))
        if fields.get("PROFILE") != "collecting-numeric-local-v1":
            raise AssertionError((name, "profile missing"))
        records.append({"name": name, "result": expected, "fields": fields})
        return fields

    fixtures = [
        ("empty", [], (3, 2), 4, 0),
        ("move", [[1, 0, 1, 7]], (3, 2), 4, 0),
        ("dependent", [[1, 0, 1, 7], [0, 0, 1, 0, 1, 3]], (3, 2), 4, 0),
        ("interval-dependent", [[1, 0, 0, 2], [0, 0, 1, 0, 1, 3]], (3, 2), 4, 0),
        ("overlap", [[1, 0, 1, 7], [1, 1, 1, 2], [0, 1, 2, 0, 0, 1]], (5, 2), 2, 64),
        ("zero-memory", [[1, 0, 1, 7]], (0, 1), 0, 0),
        ("alias-pc", [[1, 22, 0, 21]], (1, 3), 4, 128),
        ("multiply", [[0, 3, 0, 1, 0, 2]], (2, 1), 4, 0),
        ("long-multiply", [[5, 0, 1, 2, 3]], (2, 1), 4, 0),
        ("shift", [[3, 0, 0, 1, 2]], (3, 2), 4, 0),
        ("complement", [[2, 0, 0, 1]], (3, 2), 4, 0),
        ("large-exact-delay", [[1, 0, 1, 7]], (9007199254740993, 2), 4, 0),
    ]
    paths = {}
    for name, instructions, delay, capacity, entry in fixtures:
        p, m, c = (workspace / (name + suffix) for suffix in (".program", ".model", ".cert"))
        tokens_file(p, program_tokens(instructions, entry))
        tokens_file(m, model_tokens(delay, capacity))
        if name == "interval-dependent":
            intervals = [[0, 0] for _ in range(16)]
            intervals[2] = [4, 7]
            tokens_file(m, [57435052, 1, 1, capacity, *delay,
                            *(value for pair in intervals for value in pair)])
        produced = subprocess.run([str(producer), str(p), str(m), str(c), "2000"],
                                  text=True, capture_output=True, timeout=90)
        if produced.returncode:
            raise AssertionError((name, "generation", produced.stdout, produced.stderr))
        fields = check(name + "-fresh", p, m, c, "Accepted")
        if name == "large-exact-delay" and fields["ACCEPTED_BOUND"] != "4503599627370501/1":
            raise AssertionError((name, "exact rational delay was rounded or truncated", fields))
        layout = CertificateLayout(list(map(int, c.read_text().split())))
        if int(fields["ANNOTATION_VISITS"]) != layout.count:
            raise AssertionError((name, "annotation visit mismatch"))
        if int(fields["FLOW_VISITS"]) != layout.edge_count:
            raise AssertionError((name, "flow visit mismatch"))
        paths[name] = (p, m, c)

    p, m, c = paths["interval-dependent"]
    original = list(map(int, c.read_text().split()))
    layout = CertificateLayout(original)
    terminals = [a for a in layout.annotations
                 if a["pc"] == 8 and a["issued"] == 2 and all(s != 2 for s in a["slots"])]
    if not terminals or any(a["registers"][:2] != [[4, 7], [7, 10]] for a in terminals):
        raise AssertionError(("non-singleton terminal registers", terminals))
    records.append({"name": "non-singleton-terminal-intervals", "result": "Accepted",
                    "registers": {"r0": [4, 7], "r1": [7, 10]}, "terminal_rows": len(terminals)})
    changed = original.copy()
    changed[terminals[0]["register_offset"] + 3] = 9
    target = workspace / "interval-terminal-too-small.cert"
    tokens_file(target, changed)
    check("interval-terminal-too-small-unchanged-lp", p, m, target, "InvalidEvidence")

    p, m, c = paths["move"]
    original = list(map(int, c.read_text().split()))
    layout = CertificateLayout(original)
    for name, key, value, expected in [
        ("bad-entry", "entry", -1, "InvalidEvidence"),
        ("bad-coverage", "coverage", 99999, "InvalidEvidence"),
        ("false-infeasibility", "coverage", -1, "InvalidEvidence"),
        ("bad-edge-reference", "edge_reference", 99999, "InvalidEvidence"),
        ("zero-denominator", "clock_denominator", 0, "InvalidEvidence"),
        ("negative-denominator", "clock_denominator", -2, "InvalidEvidence"),
        ("huge-count-metadata", "count_nodes", 10**80, "Unknown"),
        ("huge-flow-metadata", "flow_vertices", 10**80, "Unknown"),
        ("unjustified-capacity", "flow_capacity", 0, "InvalidEvidence"),
        ("understated-cost", "flow_cost", 0, "InvalidEvidence"),
        ("invalid-column", "columns", 99999, "InvalidEvidence"),
        ("invalid-primal", "primal", -1, "InvalidEvidence"),
        ("negative-multiplier", "lower", -1, "InvalidEvidence"),
        ("understated-bound", "bound", 0, "InvalidEvidence"),
        ("false-terminal", "projection", 99999, "InvalidEvidence"),
    ]:
        changed = original.copy()
        changed[layout.locations[key]] = value
        target = workspace / (name + ".cert")
        tokens_file(target, changed)
        check(name, p, m, target, expected)
    for name, content, expected in [
        ("trailing-token", c.read_text() + "99", "InvalidEvidence"),
        ("truncated", " ".join(map(str, original[:-1])), "InvalidEvidence"),
        ("invalid-character", c.read_text() + "x", "InvalidEvidence"),
        ("wrong-version", " ".join(map(str, [original[0], 2, *original[2:]])), "Unknown"),
        ("wrong-profile", " ".join(map(str, [*original[:2], 99, *original[3:]])), "Unknown"),
        ("huge-byte-input", "0" * 1048577, "Unknown"),
    ]:
        target = workspace / (name + ".cert")
        target.write_text(content)
        check(name, p, m, target, expected)

    p2 = workspace / "mismatched.program"
    tokens_file(p2, program_tokens([[1, 0, 1, 8]]))
    check("program-binding", p2, m, c, "InvalidEvidence")
    m2 = workspace / "mismatched.model"
    tokens_file(m2, model_tokens((9, 2)))
    check("model-binding", p, m2, c, "InvalidEvidence")
    p2.write_text("\n\t" + "  \n".join(p.read_text().split()) + "\n")
    check("whitespace-binding", p2, m, c, "Accepted")
    tokens_file(p2, program_tokens([[99]]))
    check("unsupported-instruction", p2, m, c, "Unknown")
    tokens_file(m2, model_tokens((3, 0)))
    check("malformed-model", p, m2, c, "InvalidEvidence")
    check("missing-file", workspace / "does-not-exist.program", m, c, "Unknown")
    budget_cert = workspace / "budget-exhausted.cert"
    budget_cert.unlink(missing_ok=True)
    failed = subprocess.run([str(producer), str(p), str(m), str(budget_cert), "1"],
                            capture_output=True, text=True, timeout=90)
    if not failed.returncode or budget_cert.exists():
        raise AssertionError("exhausted producer budget published evidence")
    records.append({"name": "producer-budget-fails-closed", "result": "Unknown"})

    preserved_cert = workspace / "producer-preserved.cert"
    preserved_contents = b"existing destination must survive failed generation\n"
    preserved_cert.write_bytes(preserved_contents)
    failed = subprocess.run([str(producer), str(p), str(m), str(preserved_cert), "1"],
                            capture_output=True, text=True, timeout=90)
    if failed.returncode != 2 or preserved_cert.read_bytes() != preserved_contents:
        raise AssertionError("exhausted producer budget changed an existing destination")
    records.append({"name": "producer-failure-preserves-destination", "result": "Unknown"})

    for name, instructions, expected_code, expected in [
        ("producer-malformed-input", [[1, 23, 1, 7]], 1, "InvalidEvidence"),
        ("producer-unsupported-input", [[99]], 2, "Unknown"),
    ]:
        bad_program = workspace / (name + ".program")
        destination = workspace / (name + ".cert")
        destination.unlink(missing_ok=True)
        tokens_file(bad_program, program_tokens(instructions))
        failed = subprocess.run([str(producer), str(bad_program), str(m), str(destination), "2000"],
                                capture_output=True, text=True, timeout=90)
        if failed.returncode != expected_code or destination.exists():
            raise AssertionError((name, "invalid generation published evidence", failed.stdout, failed.stderr))
        records.append({"name": name, "result": expected})

    dense_program = workspace / "producer-dense-budget.program"
    dense_certificate = workspace / "producer-dense-budget.cert"
    dense_certificate.unlink(missing_ok=True)
    tokens_file(dense_program, program_tokens([[1, 0, 1, 7]] * 8))
    failed = subprocess.run([str(producer), str(dense_program), str(m), str(dense_certificate), "10000"],
                            capture_output=True, text=True, timeout=90)
    if (failed.returncode != 2 or dense_certificate.exists() or
            "dense count rows exceed" not in failed.stderr):
        raise AssertionError(("producer dense-evidence budget", failed.stdout, failed.stderr))
    records.append({"name": "producer-dense-evidence-budget", "result": "Unknown"})

    report = {
        "scope": "Format-3 collecting numeric/local-memory files; independent-input binding; full indexed checker",
        "passed": True, "checks": len(records), "records": records,
        "producer_search_excluded_from_consumer": True,
        "runtime_directory": str(workspace),
        "source_path_base": "repository-root",
        "source_sha256": {str(source.relative_to(ROOT.parent)): hashlib.sha256(source.read_bytes()).hexdigest()
                          for source in sources + [Path(__file__).resolve()]},
        "generated_sha256": {name: hashlib.sha256((workspace / name).read_bytes()).hexdigest()
                             for name in ["collecting_consumer.ml", "collecting_consumer.mli",
                                          checker.name, producer.name]},
    }
    if args.report:
        args.report.parent.mkdir(parents=True, exist_ok=True)
        args.report.write_text(json.dumps(report, indent=2) + "\n")
    print(f"collecting byte consumer: {len(records)} checks passed; artifacts: {workspace}")


if __name__ == "__main__":
    main()
