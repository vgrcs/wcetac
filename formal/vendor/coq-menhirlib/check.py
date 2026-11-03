#!/usr/bin/env python3
"""Build the unchanged vendor and kernel-check a generated parser (BSD-3-Clause)."""
from __future__ import annotations

import argparse
import hashlib
import json
from pathlib import Path
import shutil
import subprocess


ROOT = Path(__file__).resolve().parent


def digest(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--build-dir", type=Path, required=True)
    args = parser.parse_args()
    build = args.build_dir.resolve()
    if build == ROOT or ROOT in build.parents:
        parser.error("use a scratch directory outside the vendor tree")
    build.mkdir(parents=True, exist_ok=True)
    library = build / "menhirlib"
    library.mkdir(exist_ok=True)
    provenance = json.loads((ROOT / "provenance.json").read_text())
    source_names = []
    for name, expected in provenance["files"].items():
        source = ROOT / name
        if digest(source) != expected["adapted_sha256"]:
            parser.error("vendor hash mismatch: " + name)
        if name.endswith(".v"):
            shutil.copy2(source, library / name)
            source_names.append("menhirlib/" + name)
    commands = []
    with (build / "commands.log").open("w") as log:
        def run(command: list[str]) -> str:
            commands.append(command)
            result = subprocess.run(command, cwd=build, text=True,
                                    stdout=subprocess.PIPE,
                                    stderr=subprocess.STDOUT, check=False)
            log.write("$ " + " ".join(command) + "\n" + result.stdout + "\n")
            log.flush()
            if result.returncode:
                raise RuntimeError("command failed; see " + str(build / "commands.log"))
            return result.stdout

        version = run(["menhir", "--version"]).strip()
        if version != "menhir, version 20260209":
            raise RuntimeError("the generator must be Menhir 20260209")
        load_path = ["-R", "menhirlib", "MenhirLib"]
        ordered = run(["rocq", "dep", "-sort"] + load_path + source_names).split()
        for source in ordered:
            run(["rocq", "c"] + load_path + [source])
        shutil.copy2(ROOT / "smoke" / "Parser.vy", build / "Parser.vy")
        run(["menhir", "--coq", "Parser.vy"])
        generated = build / "Parser.v"
        raw_hash = digest(generated)
        source = generated.read_text()
        alias = "Module MenhirLibParser := MenhirLib.Main.Make Aut."
        if source.count(alias) != 1:
            raise RuntimeError("unexpected generated module boundary")
        source = source.replace(alias, "Module MenhirLibParser.\n"
                                "Include MenhirLib.Main.Make Aut.\n"
                                "End MenhirLibParser.")
        generated.write_text(source)
        run(["rocq", "c"] + load_path + ["Parser.v"])
        audit = "Require Import Parser.\n" + "".join(
            "Print Assumptions Parser." + name + ".\n"
            for name in ["safe", "complete", "document_correct", "document_complete"])
        (build / "Audit.v").write_text(audit)
        assumptions = run(["rocq", "c"] + load_path + ["Audit.v"])
        if assumptions.count("Closed under the global context") != 4:
            raise RuntimeError("generated parser has unexpected assumptions")
        # All imported dependencies are checked; no -admit or -norec flags.
        checked = run(["rocq", "check", "-silent"] + load_path + ["Parser", "Audit"])
        (build / "kernel-check.log").write_text(checked)
    report = {
        "generator": version,
        "vendor_sources": len(source_names),
        "generated_parser_raw_sha256": raw_hash,
        "generated_parser_checked_sha256": digest(generated),
        "adapter": "Expand the generated Main.Make module alias to an explicit Include",
        "closed_assumptions": ["safe", "complete", "document_correct", "document_complete"],
        "kernel_check": "full recursive success",
        "commands": commands,
    }
    (build / "validation.json").write_text(json.dumps(report, indent=2) + "\n")
    print("11 vendor modules and the generated parser passed full kernel checking")


if __name__ == "__main__":
    main()
