#!/usr/bin/env python3
"""Extract and exercise the verified assembly-to-WCET executable boundary.

The independent source is lexed, parsed and loaded inside the kernel. Evidence
binds the exact loaded instruction image and literal independent model tokens;
comments and metadata with the same image do not change that meaning. The
separate untrusted producer reuses existing collecting exploration. Nothing in
this test script supplies parser output, semantic successors or checking facts.
"""
from runtime_paths import runtime_source
import argparse
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess

from test_collecting_consumer import CertificateLayout, tokens_file

ROOT = Path(__file__).resolve().parent


def model_tokens(delay=(3, 2), capacity=4, interval=(-10, 10), base=0, entry="main"):
    return [57435052, 1, 2, capacity, *delay, *interval * 16,
            base, len(entry), *(ord(c) for c in entry)]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("build_dir", type=Path)
    parser.add_argument("--output-dir", type=Path)
    parser.add_argument("--report", type=Path)
    args = parser.parse_args()
    build = args.build_dir.resolve()
    workspace = (args.output_dir or build / "assembly-runtime").resolve()
    if workspace == ROOT or ROOT in workspace.parents:
        parser.error("runtime artifacts must stay outside formal sources")
    workspace.mkdir(parents=True, exist_ok=True)
    sources = [ROOT / "extraction/ExtractAssemblyConsumer.v",
               runtime_source('assembly_driver.ml'), runtime_source('assembly_producer.ml'),
               runtime_source('collecting_producer_core.ml')]
    for source in sources:
        shutil.copy2(source, workspace / source.name)
    load = ["-Q", str(build), "WcetProof", "-Q", str(build / "polyhedra"), "WcetPolyhedra",
            "-R", str(build / "menhirlib"), "MenhirLib"]
    subprocess.run([os.environ.get("WCETAC_ROCQ", "rocq"), "c", *load,
                    "ExtractAssemblyConsumer.v"], cwd=workspace, check=True)
    generated = (workspace / "assembly_consumer.ml").read_text()
    forbidden = ["invariant_test_expand", "invariant_test_find_reference", "glp_simplex",
                 "collecting_test_finite_certificate", "Sys.command", "Unix.create_process",
                 "Queue.create", "assemble_certificate"]
    if any(name in generated for name in forbidden):
        raise RuntimeError("producer/test/runtime search leaked into assembly kernel extraction")
    common = ["ocamlfind", "ocamlopt", "-thread", "-package", "zarith,rocq-runtime.kernel",
              "-linkpkg", "assembly_consumer.mli", "assembly_consumer.ml"]
    checker = workspace / "wcetac-assembly-checker"
    producer = workspace / "wcetac-assembly-producer"
    subprocess.run([*common, "assembly_driver.ml", "-o", str(checker)], cwd=workspace, check=True)
    subprocess.run([*common[:-2], "-open", "Assembly_consumer", "-c", "collecting_producer_core.ml"],
                   cwd=workspace, check=True)
    subprocess.run([*common[:-2], "assembly_consumer.cmx", "collecting_producer_core.cmx",
                    "assembly_producer.ml", "-o", str(producer)], cwd=workspace, check=True)
    records = []

    def check(name, source, model, certificate, expected):
        result = subprocess.run([str(checker), str(source), str(model), str(certificate)],
                                text=True, capture_output=True, timeout=90)
        fields = dict(line.split("=", 1) for line in result.stdout.splitlines() if "=" in line)
        code = {"Accepted": 0, "InvalidEvidence": 1, "Unknown": 2}[expected]
        if result.returncode != code or fields.get("CHECK_RESULT") != expected:
            raise AssertionError((name, result.returncode, result.stdout, result.stderr))
        if fields.get("PROFILE") != "collecting-assembly-local-v1":
            raise AssertionError((name, "profile missing", fields))
        records.append({"name": name, "result": expected, "fields": fields})
        return fields

    fixtures = [
        ("empty", "", (3, 2), 4, 0, ""),
        ("empty-label", "main:\n", (3, 2), 4, 0, "main"),
        ("move", "main:\nmov r0,#7", (3, 2), 4, 0, "main"),
        ("dependent", "main:;mov r0,#7;add r1,r0,#3", (3, 2), 4, 0, "main"),
        ("interval-dependent", "main:\nmov r0,r2\nadd r1,r0,#3\n", (3, 2), 4, 0, "main"),
        ("overlap", ".text;.align 2;main:;mov r0,#7;mov r1,#2;sub r2,r0,r1",
         (5, 2), 2, 64, "main"),
        ("zero-memory", "main:\nmov r0,#7\n", (0, 1), 0, 0, "main"),
        ("alias-pc", "main:\nmov sl,pc\n", (1, 3), 4, 128, "main"),
        ("multiply", "main:\nmul r0,r1,r2\n", (2, 1), 4, 0, "main"),
        ("long-multiply", "main:\nsmull r0,r1,r2,r3\n", (2, 1), 4, 0, "main"),
        ("shift", "main:\nmov r0,r1,lsl #2\n", (3, 2), 4, 0, "main"),
        ("complement", "main:\nmvn r0,r1\n", (3, 2), 4, 0, "main"),
        ("negative", "main:\nmov r0,#-17\n", (3, 2), 4, 0, "main"),
        ("metadata", ".text\n.align 2\n.global main\n.type main,%function\nmain:\nmov r0,#7\n",
         (3, 2), 4, 4096, "main"),
        ("large-exact-delay", "main:\nmov r0,#7\n", (9007199254740993, 2), 4, 0, "main"),
    ]
    paths = {}
    for name, source, delay, capacity, base, entry in fixtures:
        p, m, c = (workspace / (name + suffix) for suffix in (".s", ".model", ".cert"))
        p.write_text(source)
        tokens_file(m, model_tokens(delay, capacity, base=base, entry=entry))
        if name == "interval-dependent":
            intervals = [[0, 0] for _ in range(16)]
            intervals[2] = [4, 7]
            tokens_file(m, [57435052, 1, 2, capacity, *delay,
                            *(value for pair in intervals for value in pair),
                            base, len(entry), *(ord(c) for c in entry)])
        produced = subprocess.run([str(producer), str(p), str(m), str(c), "2000"],
                                  text=True, capture_output=True, timeout=90)
        if produced.returncode:
            raise AssertionError((name, "generation", produced.stdout, produced.stderr))
        fields = check(name + "-fresh", p, m, c, "Accepted")
        if name == "large-exact-delay" and fields["ACCEPTED_BOUND"] != "4503599627370501/1":
            raise AssertionError((name, "exact rational delay was rounded or truncated", fields))
        raw = list(map(int, c.read_text().split()))
        if raw[:3] != [57434343, 3, 2]:
            raise AssertionError((name, "wrong certificate profile", raw[:3]))
        layout = CertificateLayout(raw)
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
        raise AssertionError(("assembly non-singleton terminal registers", terminals))
    records.append({"name": "assembly-non-singleton-terminal-intervals", "result": "Accepted",
                    "registers": {"r0": [4, 7], "r1": [7, 10]}, "terminal_rows": len(terminals)})
    changed = original.copy()
    changed[terminals[0]["register_offset"] + 3] = 9
    target = workspace / "interval-terminal-too-small.cert"
    tokens_file(target, changed)
    check("assembly-terminal-too-small-unchanged-lp", p, m, target, "InvalidEvidence")

    # Preserve the requested cyclic source as an explicit OPEN milestone.
    # Unknown is a scope check, not successful loop certification. Do not
    # replace it with three straight-line copies or a producer depth cutoff.
    loop_source = workspace / "countdown-pending.s"
    loop_model = workspace / "countdown-pending.model"
    loop_certificate = workspace / "countdown-pending.cert"
    loop_source.write_text("main:\nloop:\nadd r1,r1,#1\nsub r0,r0,#1\ncmp r0,#0\nbne loop\n")
    tokens_file(loop_model, [57435052, 1, 2, 4, 3, 2, 1, 3, 4, 7,
                            *([0, 0] * 14), 0, 4, 109, 97, 105, 110])
    loop_certificate.unlink(missing_ok=True)
    pending = subprocess.run([str(producer), str(loop_source), str(loop_model),
                              str(loop_certificate), "2000"], capture_output=True, text=True, timeout=90)
    if pending.returncode != 2 or loop_certificate.exists():
        raise AssertionError(("unproved countdown profile admitted", pending.stdout, pending.stderr))
    records.append({"name": "countdown-milestone-still-unsupported", "result": "Unknown",
                    "loop_wcet_established": False})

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
        ("certificate-trailing-token", c.read_text() + "99", "InvalidEvidence"),
        ("certificate-truncated", " ".join(map(str, original[:-1])), "InvalidEvidence"),
        ("certificate-invalid-character", c.read_text() + "x", "InvalidEvidence"),
        ("certificate-wrong-version", " ".join(map(str, [original[0], 2, *original[2:]])), "Unknown"),
        ("certificate-numeric-profile", " ".join(map(str, [*original[:2], 1, *original[3:]])), "Unknown"),
        ("certificate-unknown-profile", " ".join(map(str, [*original[:2], 99, *original[3:]])), "Unknown"),
        ("certificate-byte-budget", "0" * 1048577, "Unknown"),
    ]:
        target = workspace / (name + ".cert")
        target.write_text(content)
        check(name, p, m, target, expected)

    for name, source, expected in [
        ("source-binding", "main:;mov r0,#8", "InvalidEvidence"),
        ("source-added-instruction", "main:;mov r0,#7;mov r1,#1", "InvalidEvidence"),
        ("source-whitespace", "\n\tmain:\r\n mov\t r0 , #7 \r\n", "Accepted"),
        ("source-comments", "@ fake: mov r0,#99\nmain:;mov r0,#7 @ ; mov r0,#99", "Accepted"),
        ("source-equivalent-metadata", ".text;.align 2;.global main;.type main,%function;main:;mov r0,#7", "Accepted"),
        ("source-equivalent-extra-label", "main:;same_address:;mov r0,#7;end:", "Accepted"),
        ("source-trailing-invalid-byte", "main:;mov r0,#7!", "InvalidEvidence"),
        ("source-trailing-nul", "main:;mov r0,#7\0", "InvalidEvidence"),
        ("source-injected-eof", "main:;mov r0,#7;EOF;mov r0,#99", "Unknown"),
        ("source-injected-stop", "main:;mov r0,#7;STOP", "Unknown"),
        ("source-unknown-directive", "main:;.word 7;mov r0,#7", "Unknown"),
        ("source-branch", "main:;b main", "Unknown"),
        ("source-computed-pc", "main:;mov pc,lr", "Unknown"),
        ("source-upper-case-not-silently-lowered", "main:;MOV r0,#7", "Unknown"),
        ("source-later-entry", "helper:;mov r1,#1;main:;mov r0,#7", "Unknown"),
        ("source-duplicate-label", "main:;mov r0,#7;main:", "InvalidEvidence"),
        ("source-unresolved-export", ".global absent;main:;mov r0,#7", "InvalidEvidence"),
        ("source-register-prefix", "main:;mov r0suffix,#7", "InvalidEvidence"),
        ("source-numeric-suffix", "main:;mov r0,#7junk", "InvalidEvidence"),
        ("source-hex-not-split", "main:;mov r0,#0x7", "InvalidEvidence"),
        ("source-missing-comma", "main:;mov r0 #7", "InvalidEvidence"),
        ("source-trailing-comma", "main:;mov r0,#7,", "InvalidEvidence"),
        ("source-literal-overflow", "main:;mov r0,#4294967296", "InvalidEvidence"),
        ("source-byte-budget", " " * 1048577, "Unknown"),
    ]:
        target = workspace / (name + ".s")
        target.write_text(source)
        check(name, target, m, c, expected)

    for name, tokens, expected in [
        ("model-binding", model_tokens((9, 2)), "InvalidEvidence"),
        ("model-base-binding", model_tokens(base=4), "InvalidEvidence"),
        ("model-negative-base", model_tokens(base=-4), "InvalidEvidence"),
        ("model-unaligned-base", model_tokens(base=2), "InvalidEvidence"),
        ("model-entry-unresolved", model_tokens(entry="absent"), "InvalidEvidence"),
        ("model-entry-missing", model_tokens(entry=""), "InvalidEvidence"),
        ("model-entry-space", model_tokens(entry="main "), "InvalidEvidence"),
        ("model-entry-nonascii", model_tokens(entry="m\u00e1in"), "InvalidEvidence"),
        ("model-entry-truncation", [*model_tokens()[:-4], 365, 97, 105, 110], "InvalidEvidence"),
        ("model-zero-denominator", model_tokens((3, 0)), "InvalidEvidence"),
        ("model-negative-delay", model_tokens((-3, 2)), "InvalidEvidence"),
        ("model-trailing-token", [*model_tokens(), 99], "InvalidEvidence"),
        ("model-numeric-profile", [57435052, 1, 1, *model_tokens()[3:]], "Unknown"),
        ("model-unknown-version", [57435052, 2, *model_tokens()[2:]], "Unknown"),
    ]:
        target = workspace / (name + ".model")
        tokens_file(target, tokens)
        check(name, p, target, c, expected)

    spaced_model = workspace / "model-whitespace.model"
    spaced_model.write_text("\n\t" + " \n".join(m.read_text().split()) + "\n")
    check("model-whitespace-binding", p, spaced_model, c, "Accepted")
    check("missing-file", workspace / "does-not-exist.s", m, c, "Unknown")

    for name, source, budget, expected_code, preserved in [
        ("producer-budget", p.read_text(), "1", 2, None),
        ("producer-failure-preserves-destination", p.read_text(), "1", 2, b"existing evidence\n"),
        ("producer-invalid-source", "main:;mov r0,#", "2000", 1, None),
        ("producer-unsupported-source", "main:;b main", "2000", 2, None),
        ("producer-later-entry", "helper:;mov r1,#1;main:;mov r0,#7", "2000", 2, None),
        ("producer-dense-evidence-budget", "main:;" + ";".join(["mov r0,#7"] * 8), "10000", 2, None),
    ]:
        program = workspace / (name + ".s")
        destination = workspace / (name + ".cert")
        program.write_text(source)
        destination.unlink(missing_ok=True)
        if preserved is not None:
            destination.write_bytes(preserved)
        failed = subprocess.run([str(producer), str(program), str(m), str(destination), budget],
                                capture_output=True, text=True, timeout=90)
        unchanged = (destination.read_bytes() == preserved) if preserved is not None else not destination.exists()
        if failed.returncode != expected_code or not unchanged:
            raise AssertionError((name, "failed generation changed evidence", failed.stdout, failed.stderr))
        records.append({"name": name, "result": "Unknown" if expected_code == 2 else "InvalidEvidence"})

    report = {
        "scope": "Format-3 profile-2 verified assembly/local-memory files; complete frontend and indexed checking",
        "passed": True, "checks": len(records), "records": records,
        "producer_search_excluded_from_consumer": True,
        "runtime_directory": str(workspace),
        "source_path_base": "repository-root",
        "source_sha256": {str(source.relative_to(ROOT.parent)): hashlib.sha256(source.read_bytes()).hexdigest()
                          for source in sources + [Path(__file__).resolve(), ROOT / "test_collecting_consumer.py"]},
        "generated_sha256": {name: hashlib.sha256((workspace / name).read_bytes()).hexdigest()
                             for name in ["assembly_consumer.ml", "assembly_consumer.mli",
                                          checker.name, producer.name]},
    }
    if args.report:
        args.report.parent.mkdir(parents=True, exist_ok=True)
        args.report.write_text(json.dumps(report, indent=2) + "\n")
    print(f"assembly byte consumer: {len(records)} checks passed; artifacts: {workspace}")


if __name__ == "__main__":
    main()
