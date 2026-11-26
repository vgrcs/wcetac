# WCETAC — Companion Technical Notes (editable LaTeX)

This folder contains **four existing standalone technical-note source projects**, produced alongside the WCETAC journal manuscript. The source is gathered here rather than rewritten. These are **not** the journal article and **not** the six-report technical-report suite from 18–19 November.

## Contents

1. `01-fixpoint-calculation-validation-v1.2/` — *Fixpoint Calculation and Fixpoint Validation in Abstract Interpretation*, version 1.2, 19 Nov 2026. The main document is `fixpoint-calculation-validation.tex`; it inputs independent chapters for domains, semantics, calculation, validation, example, formulas and references. The package also includes the original source/provenance and correspondence records.
2. `02-capacitated-network-flows-v1.1/` — *Capacitated Network Flows — LP Relaxation, Duality, and Exact Certificates*, version 1.1, 19 Nov 2026. Main file `capacitated-flows.tex`, with a vector figure, transcript data and build scripts.
3. `03-semantic-foundations-execution-to-flow-2026-11-25/` — *WCETAC — Semantic Foundations and Execution-to-Flow Correspondence*, 25 Nov 2026. Self-contained LaTeX and Markdown.
4. `04-operational-semantics-mathematical-foundations-2026-11-25/` — *WCETAC — Operational Semantics and Mathematical Foundations*, 25 Nov 2026. Self-contained LaTeX and Markdown.

## Building from LaTeX sources

Run from the relevant subfolder:

```
cd 01-fixpoint-calculation-validation-v1.2
pdflatex -interaction=nonstopmode -halt-on-error fixpoint-calculation-validation.tex
pdflatex -interaction=nonstopmode -halt-on-error fixpoint-calculation-validation.tex
```

```
cd 02-capacitated-network-flows-v1.1
pdflatex -interaction=nonstopmode -halt-on-error capacitated-flows.tex
pdflatex -interaction=nonstopmode -halt-on-error capacitated-flows.tex
```

For the 25 November notes use **lualatex** on the corresponding `WCETAC-*.tex` source, generally twice for cross-references.

The network-flow note's `build.py` can additionally append an optional plain-text mathematical transcript if Python `pypdf` and `reportlab` are available. **No redistributable font binary is included in this bundle.** The bundled copy of `build_appendix.py` changes only its font selection to use ReportLab's built-in PDF Helvetica/Helvetica-Bold instead of the original font files. The mathematical LaTeX source, formulas and figure are unchanged.

## Separate six-report technical-report suite

An earlier six-report series was produced alongside the journal, covering (1) architecture and related work; (2) value analysis/traversal bounds; (3) cache/pipeline timing; (4) LP relaxation; (5) one-pass checking; (6) LR service. Its original source archive is available in the project's ChatGPT Library under `wcetac-multicore-reports-2026-11-19.zip` and is not reproduced here because the ZIP's original bytes were unavailable for programmatic extraction in this session. **This bundle does not claim to contain that six-report archive.**

## Provenance and limitations

A further standalone note, *Latency–Rate Service*, version 1.0 (19 Nov 2026), is recorded in the project Library as `latency-rate-service-v1.0-2026-11-19.pdf`. An editable TeX source for that standalone note was not available in the current working container, so it has not been reconstructed or silently substituted.

The original LaTeX sources above are historical documents and may not reflect subsequent corrections made in the 26 Nov journal or new constructive LR/RR theorems. Do not treat them as the latest verified theorem statements. No new math/Rocq proofs were written for this source bundle. SHA256SUMS.txt records hashes of the included files.
