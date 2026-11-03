"""Reproduce the declared assembly grammar on the pinned Menhir/Rocq stack."""
import hashlib
import json
import shutil


def normalize_generated(source, provenance):
    adapter = provenance["generated_source_adapter"]
    if source.count(adapter["replace"]) != 1:
        raise ValueError("unexpected Menhir generated module boundary")
    return source.replace(adapter["replace"], adapter["with"])


def regenerate_assembly(root, build, run, log):
    """Check exact regeneration, including the checked module-packaging adapter."""
    version = run(["menhir", "--version"], cwd=build, log=log, capture=True).strip()
    if version != "menhir, version 20260209":
        raise ValueError("expected locked Menhir 20260209; got " + version)
    provenance = json.loads((root / "vendor/coq-menhirlib/provenance.json").read_text())
    grammar = root / "grammar/AssemblyParser.vy"
    generated_dir = build / "generated-parser"
    generated_dir.mkdir(exist_ok=True)
    shutil.copy2(grammar, generated_dir / grammar.name)
    flags = ["--coq", "--coq-no-complete"]
    run(["menhir"] + flags + [grammar.name], cwd=generated_dir, log=log, capture=True)
    generated = generated_dir / "AssemblyParser.v"
    raw = generated.read_bytes()
    adapted = normalize_generated(raw.decode(), provenance).encode()
    committed = root / "theories/AssemblyParser.v"
    if adapted != committed.read_bytes():
        raise ValueError("AssemblyParser.v differs from its regenerated grammar")
    generated.write_bytes(adapted)
    result = {
        "generator": version,
        "generator_flags": flags,
        "proof_scope": "Parser soundness; the project separately proves complete input consumption. Parser completeness is not used.",
        "grammar_sha256": hashlib.sha256(grammar.read_bytes()).hexdigest(),
        "raw_generated_sha256": hashlib.sha256(raw).hexdigest(),
        "checked_generated_sha256": hashlib.sha256(adapted).hexdigest(),
        "adapter": provenance["generated_source_adapter"],
        "committed_source_equal": True,
    }
    (build / "parser-generation.json").write_text(json.dumps(result, indent=2) + "\n")
    return result
