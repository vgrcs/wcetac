"""Build the complete note using pdflatex, pypdf and reportlab."""
from pathlib import Path
import shutil
import subprocess
import sys

root = Path(__file__).resolve().parent
if shutil.which("pdflatex") is None:
    raise SystemExit("pdflatex is required (for example, a current TeX Live installation).")
for pass_number in range(1, 4):
    print(f"LaTeX pass {pass_number}/3", flush=True)
    subprocess.run(
        ["pdflatex", "-interaction=nonstopmode", "-halt-on-error",
         "-file-line-error", "capacitated-flows.tex"],
        cwd=root, check=True,
    )
subprocess.run([sys.executable, str(root / "build_appendix.py")], cwd=root, check=True)
