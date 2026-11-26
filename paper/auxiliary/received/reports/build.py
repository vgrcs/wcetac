#!/usr/bin/env python3
"""Build the independent report PDFs; never builds or modifies proof sources."""
from pathlib import Path
import hashlib
import json
import re
import subprocess

ROOT = Path(__file__).resolve().parent
BUILD = ROOT / "build"


def main():
    BUILD.mkdir(exist_ok=True)
    results = []
    documents = sorted((ROOT / "reports").glob("*.tex")) + sorted((ROOT / "manuscript").glob("*.tex"))
    for source in documents:
        command = ["latexmk", "-pdf", "-interaction=nonstopmode",
                   "-halt-on-error", "-outdir=build", str(source.relative_to(ROOT))]
        result = subprocess.run(command, cwd=ROOT, text=True,
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        (BUILD / (source.stem + "-build.log")).write_text(result.stdout)
        if result.returncode:
            raise SystemExit(result.stdout[-8000:])
        log = (BUILD / (source.stem + ".log")).read_text(errors="replace")
        warnings = [line for line in log.splitlines()
                    if re.search(r"Overfull|undefined|Missing character|LaTeX Warning", line)]
        pdf = BUILD / (source.stem + ".pdf")
        info = subprocess.check_output(["pdfinfo", str(pdf)], text=True)
        pages = int(re.search(r"^Pages:\s+(\d+)", info, re.M)[1])
        results.append({"source": str(source.relative_to(ROOT)), "pages": pages,
                        "pdf": str(pdf.relative_to(ROOT)), "warnings": warnings,
                        "sha256": hashlib.sha256(pdf.read_bytes()).hexdigest()})
        print(f"{source.stem}: {pages} pages, {len(warnings)} warnings")
    inputs = documents + sorted((ROOT / "shared").glob("*.tex"))
    record = {"scope": "LaTeX compilation and log checks; not scientific peer review",
              "reports": results,
              "sources": {str(p.relative_to(ROOT)): hashlib.sha256(p.read_bytes()).hexdigest()
                          for p in inputs}}
    (BUILD / "build-validation.json").write_text(json.dumps(record, indent=2) + "\n")
    if any(row["warnings"] for row in results):
        raise SystemExit("Inspect report warnings in build/build-validation.json")


if __name__ == "__main__":
    main()
