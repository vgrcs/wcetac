# WCETAC — 26 November manuscript revision, mathematical review resolution

## Entry points

- `article.pdf`: revised journal PDF (55 pages)
- `article.tex`: source root
- `appendices/2026-semantics-and-example.tex`: timing/graph/LP/cost mathematical appendices
- `appendices/2026-machine-proof-details.tex`: source-defined machine cases and proofs
- `appendices/expanded-mathematics.tex`: preserved existing formal mathematical appendix
- `appendices/rocq-interfaces.tex`: preserved Rocq declaration appendix
- `REVIEW-RESOLUTION-2026-11-26.md`: issue-by-issue response to the attached external review
- `evidence/`: original 26 November example (unmodified)
- `historical-26-Nov-baseline.sha256`: original manuscript hash manifest, kept for comparison only
- `SHA256SUMS-2026-11-26-R2`: current file hashes, generated after PDF publication

## Reproduction

From the archive root:

```sh
latexmk -pdf -interaction=nonstopmode -halt-on-error article.tex
python evidence/verify_example.py
```

Do not infer a new Rocq proof audit from this manuscript compile. The indexed source proof records and full mechanization remain in the separate 25/26 November WCETAC source-review archives.
