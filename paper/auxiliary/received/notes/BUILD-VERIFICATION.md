# Compilation verification — 26 November 2026

All four gathered source projects compiled successfully using their stated LaTeX engines, two passes each:

- Fixpoint note: `pdflatex` → `fixpoint-calculation-validation.pdf`.
- Capacitated flows note: `pdflatex` → `capacitated-flows.pdf` (LaTeX main text).
- Execution-to-flow note: `lualatex` → `WCETAC-semantic-foundations-execution-to-flow-2026-11-25.pdf`.
- Operational semantics note: `lualatex` → `WCETAC-operational-semantics-mathematical-foundations-2026-11-25.pdf`.

Compile checks ran on a working copy after the original ZIP was assembled, to avoid adding build artifacts or generated font resources into the source-only archive. The optional transcript-appendix builder in the network-flow note was **not** executed; its font-selection adaptation is documented in the main README.

No original mathematical LaTeX source files were modified. No Rocq proofs or checker programs were modified.
