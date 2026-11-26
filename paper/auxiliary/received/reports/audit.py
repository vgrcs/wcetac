#!/usr/bin/env python3
"""Check manuscript locators, not English theorem equivalence or proof validity."""
from pathlib import Path
import hashlib
import json
import re
import statistics

ROOT = Path(__file__).resolve().parent
REPO = ROOT.parents[1]
MANIFEST = REPO / "audit/2026-11-17/consumer-complexity/validation.json"


def main():
    manifest = json.loads(MANIFEST.read_text())
    supplement = json.loads((REPO / "audit/2026-11-19/lr-resource-review/validation.json").read_text())
    if not supplement["kernel_checked"]:
        raise ValueError("LR review additions lack independent kernel validation")
    manifest["source_sha256"].update(supplement["source_sha256"])
    rr = json.loads((REPO / "audit/2026-11-19/rr-consumer-integration/validation.json").read_text())
    if not rr["kernel_checked"]:
        raise ValueError("RR integration lacks independent kernel validation")
    manifest["source_sha256"].update(rr["source_sha256"])
    entries, problems = [], []
    documents = sorted((ROOT / "reports").glob("*.tex")) + sorted((ROOT / "manuscript").glob("*.tex"))
    for report in documents:
        for module, name in re.findall(r"\\rocq\{([^}]+)\}\{([^}]+)\}", report.read_text()):
            relative = f"theories/{module}.v"
            source = REPO / "formal" / relative
            if not source.exists():
                problems.append(f"{report.name}: missing {source}")
                continue
            text = source.read_text()
            matches = list(re.finditer(
                rf"(?m)^\s*(?:Theorem|Lemma|Corollary|Definition|Record|Inductive)\s+{re.escape(name)}\b",
                text))
            digest = hashlib.sha256(source.read_bytes()).hexdigest()
            if len(matches) != 1:
                problems.append(f"{module}.{name}: {len(matches)} declarations")
            if manifest["source_sha256"].get(relative) != digest:
                problems.append(f"{module}: source differs from validated manifest")
            entries.append({"report": report.name, "module": module, "declaration": name,
                            "line": text[:matches[0].start()].count("\n") + 1 if matches else None,
                            "source_sha256": digest})
    example_path = ROOT / "examples/countdown/results.json"
    example = json.loads(example_path.read_text())
    expected = {"local": ("34/1", 45690), "lr": ("37/1", 45694)}
    for case in example["cases"]:
        bound, size = expected[case["profile"]]
        if f"ACCEPTED_BOUND={bound}\n" not in case["checker"]["stdout"]:
            problems.append(f"{case['profile']}: example objective differs from manuscript")
        if case["certificate_bytes"] != size:
            problems.append(f"{case['profile']}: example size differs from manuscript")
        if "annotations=125 edges=128 count=3" not in case["producer"]["stderr"]:
            problems.append(f"{case['profile']}: example structure differs from manuscript")
        for name, digest in case["files"].items():
            if hashlib.sha256((example_path.parent / name).read_bytes()).hexdigest() != digest:
                problems.append(f"Example input/evidence hash changed: {name}")
    if example["cross_model"]["returncode"] != 2 or example["changed_parameters"]["returncode"] != 1:
        problems.append("Example model/format rejection results changed")
    suite_path = ROOT / "examples/suite/results.json"
    suite = json.loads(suite_path.read_text())
    if len(suite["cases"]) != 12:
        problems.append("Expected twelve suite cases")
    for case in suite["cases"]:
        if case["checker"]["returncode"] or "CHECK_RESULT=Accepted" not in case["checker"]["stdout"]:
            problems.append("Suite consumer did not accept: " + case["program"])
        for name, digest in case["files"].items():
            if hashlib.sha256((suite_path.parent / name).read_bytes()).hexdigest() != digest:
                problems.append("Suite file changed: " + name)
    if suite["unsupported"]["result"]["returncode"] != 2:
        problems.append("Unsupported source did not return Unknown")
    if hashlib.sha256((suite_path.parent / "unsupported-call.s").read_bytes()).hexdigest() != suite["unsupported"]["source_sha256"]:
        problems.append("Unsupported source changed")
    measured_path = ROOT / "examples/suite/measurements.json"
    measured = json.loads(measured_path.read_text())
    if measured["suite_sha256"] != hashlib.sha256(suite_path.read_bytes()).hexdigest():
        problems.append("Measurement suite identity changed")
    if len(measured["cases"]) != 12:
        problems.append("Expected twelve measured cases")
    measurement_table = (ROOT / "shared/measurement-table.tex").read_text()
    for case in measured["cases"]:
        if len(case["samples"]) != 7:
            problems.append("Expected seven measured samples")
        for component in ("producer", "checker"):
            wall = [s[component]["wall_ms"] for s in case["samples"]]
            expected_stats = dict(median_ms=statistics.median(wall), min_ms=min(wall), max_ms=max(wall),
                max_rss_kib=max(s[component]["max_rss_kib"] for s in case["samples"]))
            if case[component] != expected_stats:
                problems.append("Measurement summary differs from raw samples")
        row = f"{case['program']} ({case['profile']}) & {case['producer']['median_ms']:.2f} & {case['checker']['median_ms']:.2f} & {case['checker']['max_rss_kib']}"
        if row not in measurement_table:
            problems.append("Measurement table differs from samples")
        for sample in case["samples"]:
            if f"ACCEPTED_BOUND={case['bound']}" not in sample["checker"]["stdout"]:
                problems.append("Measured certificate did not receive expected bound")
    output = ROOT / "build/locator-audit.json"
    output.parent.mkdir(exist_ok=True)
    record = {"scope": "declaration existence and validated-source identity only",
              "proof_manifest_sha256": hashlib.sha256(MANIFEST.read_bytes()).hexdigest(),
              "locators": entries,
              "example_results_sha256": hashlib.sha256(example_path.read_bytes()).hexdigest(),
              "suite_results_sha256": hashlib.sha256(suite_path.read_bytes()).hexdigest(),
              "measurement_results_sha256": hashlib.sha256(measured_path.read_bytes()).hexdigest(),
              "problems": problems}
    output.write_text(json.dumps(record, indent=2) + "\n")
    print(f"Checked {len(entries)} locators across {len(set(e['module'] for e in entries))} modules")
    if problems:
        raise SystemExit("\n".join(problems))


if __name__ == "__main__":
    main()
