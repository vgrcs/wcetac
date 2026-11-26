# WCETAC — mathematically expanded journal baseline, 26 November 2026

- `article.tex`: authoring source for the revised 61-page article.
- `article.pdf`: compiled artifact.
- `appendices/2026-machine-proof-details.tex`: expanded P.2, P.3 and P.5.
- `appendices/expanded-mathematics.tex`: explicit architectural-count relation.
- `appendices/2026-semantics-and-example.tex`: qualified work/query budget accounting.
- `FINAL-REVIEW-RESPONSE.md`: detailed claim-to-source and validation record.
- `evidence/verify_example.py`: independent exact rational arithmetic consistency check.
- `revision/HISTORICAL-R2-SHA256SUMS`: historical (old) baseline only; **not valid for modified source**.
- `SHA256SUMS-FINAL`: current source manifest, omitting itself.

Rebuild from this directory using `latexmk -pdf article.tex` (pdflatex/TikZ/graphics packages as indicated in the source). No Rocq proof source was modified. The source comparison uses the separate archive `wcetac-proof-chain-closure-review-2026-11-25.zip`.
