# Journal manuscript

[Read the paper](article.pdf). This is the reviewed 1 December 2026 manuscript.
The mathematical LaTeX sources and supplied PDF are retained unchanged from
`WCETAC-journal-referee-revision-2026-12-01-source.zip`.

## Contents

- `article.tex`, `references.tex`: main text and bibliography.
- `appendices/`: mathematical proofs, Rocq interfaces and declaration excerpts.
- `figures/`: diagrams used by the paper.
- `evidence/`: countdown source, model, certificate and explanatory numerical data.
- [Reproduction](ARTIFACT-REPRODUCTION.md): build, example replay and proof checks.
- [Artifact scope](START-HERE.md): what this checkout supplies.
- `ARTIFACT-MANIFEST.sha256`: hashes of the public manuscript files.

Build from the repository root with `python3 scripts/build_journal.py`.
This requires `latexmk`, pdfLaTeX and the LaTeX packages imported by `article.tex`.
Output goes to `build/paper/journal/article.pdf`; the supplied PDF is preserved.

The paper describes separately distributed historical proof archives. Those
archives and their recorded logs are not included here. The current proof
sources, pinned dependencies and checking scripts are in `../../formal/`.
Rebuilding this document is not a fresh kernel verification of those proofs.
