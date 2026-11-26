"""Compile the note and check document integrity, not mathematical correctness."""
from pathlib import Path
import hashlib
import json
import re
import subprocess
import sys

ROOT = Path(__file__).resolve().parent
BUILD = ROOT / "build"
BUILD.mkdir(exist_ok=True)
STEM = "fixpoint-calculation-validation"
subprocess.run([sys.executable, str(ROOT / "build_ledger.py")], check=True, cwd=ROOT)
run = subprocess.run(
    ["latexmk", "-pdf", "-interaction=nonstopmode", "-halt-on-error",
     "-file-line-error", "-outdir=build", STEM + ".tex"],
    cwd=ROOT, text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
)
(BUILD / "latex-build.log").write_text(run.stdout)
if run.returncode:
    print(run.stdout[-12000:])
    raise SystemExit(run.returncode)
log = (BUILD / (STEM + ".log")).read_text(errors="replace")
warnings = [line for line in log.splitlines()
            if re.search(r"Overfull|undefined|Missing character|LaTeX Warning", line)]
pdf = BUILD / (STEM + ".pdf")
info = subprocess.check_output(["pdfinfo", str(pdf)], text=True)
pages = int(re.search(r"^Pages:\s+(\d+)", info, re.M)[1])
subprocess.run(["pdftotext", "-layout", str(pdf), str(BUILD / (STEM + ".txt"))], check=True)
record = {
    "scope": "Compilation, references, extraction and formula-ledger coverage only; no inference of mathematical or implementation correctness.",
    "pages": pages,
    "warnings": warnings,
    "numbered_displays": len(json.loads((ROOT / "formula-ledger.json").read_text())),
    "pdf_sha256": hashlib.sha256(pdf.read_bytes()).hexdigest(),
}
(BUILD / "build-validation.json").write_text(json.dumps(record, indent=2) + "\n")
print(f"{pages} pages; {len(warnings)} flagged warnings; {record['numbered_displays']} ledger entries.")
if warnings:
    print("\n".join(warnings))
    raise SystemExit(1)
