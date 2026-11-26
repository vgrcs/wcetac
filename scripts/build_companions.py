#!/usr/bin/env python3
"""Build selected companion notes into repository-local generated directories."""
from pathlib import Path
import subprocess
ROOT = Path(__file__).resolve().parents[1]
for folder, main in [('fixpoint', 'fixpoint-calculation-validation.tex'),
                     ('flows', 'capacitated-flows.tex')]:
    output = ROOT / 'build/paper/companions' / folder
    output.mkdir(parents=True, exist_ok=True)
    subprocess.run(['latexmk', '-pdf', '-interaction=nonstopmode', '-halt-on-error',
                    '-outdir=' + str(output), main],
                   cwd=ROOT / 'paper/companions' / folder, check=True)
    print(output / Path(main).with_suffix('.pdf'))
