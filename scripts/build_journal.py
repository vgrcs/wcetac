#!/usr/bin/env python3
"""Build the current journal without putting LaTeX intermediates in its sources."""
import argparse
from pathlib import Path
import subprocess

ROOT = Path(__file__).resolve().parents[1]

def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, default=ROOT / 'build/paper/journal')
    args = parser.parse_args()
    output = args.output.resolve()
    output.mkdir(parents=True, exist_ok=True)
    subprocess.run(['latexmk', '-pdf', '-interaction=nonstopmode', '-halt-on-error',
                    '-outdir=' + str(output), 'article.tex'],
                   cwd=ROOT / 'paper/journal', check=True)
    print(output / 'article.pdf')

if __name__ == '__main__':
    main()
