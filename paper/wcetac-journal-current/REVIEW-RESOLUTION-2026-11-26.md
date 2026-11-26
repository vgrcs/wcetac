# WCETAC journal — response to 26 November mathematical/source-fidelity review

**Revision basis.** The complete 26 November editable manuscript project, not a PDF reconstruction; the user-supplied `Markdown colado.md` review; Rocq source definitions from `wcetac-cfg-timing-presentation-review-2026-11-26.zip`. This is a **manuscript-only** revision. No producer/checker source, Rocq proof, theorem statement, or certificate is changed.

## Resolution matrix

| Review observation | Manuscript action | Status |
| --- | --- | --- |
| A. Architectural count vs machine rounds | Architectural `a ->_A a'` step is distinct from machine rounds; potential and rank apply only to source steps, followed by a separate retirement projection and 5-round machine accounting (Section 5 and new Appendix P) | Corrected and given a mathematical derivation |
| B. Checker coverage versus graph exactness | Table of obligations and accepted-evidence proof require *every generated labelled successor* to be covered by a checked referenced edge; extra graph edges are allowed | Corrected |
| C. Resource delay spanning rounds | Blocking fetch service completes within its completed machine round; clock-envelope slack, not response spread across completed rounds, explains cumulative charges | Corrected |
| D. Exact primal/dual acceptance | Full primal feasibility, dual feasibility, equal objectives and accepted claimed bound included in `ValidLR` and Theorem 7.1 | Corrected |
| E. Exact resource theorem route | Main finite-maximal LR theorem uses `cfg_lr_observed_trace` + `machine_path_resource`. Raw/coherent LR and RR use distinct interfaces and premises. No unsupported raw RR bridge claimed | Corrected |
| F. Register/control constructive scope | Explicit per-profile scope table distinguishes finite-maximal, infinite exclusion and constructive existence; typed RR result distinguished from source decoder | Corrected |
| G. Request vs occurrence identity | Issue counter increments on every issued fetch; request counter only on miss; full emitted request ID separate from occurrence ID | Corrected |
| H. Pipeline representation and phase type | Pair of `order_value` and one `collecting_finite_core`, four active phases and two reusable states; supported source instructions described | Corrected |
| Example: 34 vs 37 | Current model uses 34 at theta=1/2 rho=1, historical 37 identified as different parameters | Corrected |
| Example: PC and selected path | PC remains zero through A19, changes on A19->A23; observed 31 nonzero edge dimensions distinct | Corrected |
| Example: source exit | PC 12 is independently declared absent instruction, not `exit` opcode | Corrected |
| Incidence and self-loops | Explicit indicator difference, making self-loop column zero | Corrected |
| Machine case definitions | New Appendix P gives phase/slot arbitration, source instructions, issue, retirement, buffered branch decision, branch flush/redirection, count projection, collecting coverage, terminal reflection, normalization | Expanded; see remaining limitation below |
| LP polytope | Compactness applies to *real* feasible polytope, with rational/integral optimal vertices established separately; cited standard vertex and LP duality theorems | Corrected |
| Checker complexity | Timing-row scan vs wrapper distinguished; decoded LR budget expanded and frontend/bit-cost limitations clarified | Corrected |

## Remaining scientific boundary (not concealed)

The new mathematical machine appendix provides a source-faithful case presentation and conventional derived proofs. It **still relies** on the existing Rocq case-correctness and progress lemmas for (i) exact collecting-transfer soundness over all represented normalized configurations, (ii) the difficult no-retirement distance bound including branch/control cases, and (iii) occurrence normalization. They are identified by exact lemma names; their *full proof terms* have not been rederived independently in this manuscript. The paper should not claim to furnish a new independently proved reference-machine semantics or fully standalone line-by-line proofs of all operational case lemmas.

The generic observed LR finite-maximal theorem retains the full `machine_path_resource` assumption, while the raw coherent LR existence result assumes `machine_coherent_resource`. `machine_path_resource_implies_coherent` is a one-way established connection; RR has its separate operational proof route and is not asserted to satisfy every field of either indexed record. The physical CPU implementation remains outside the current formal model.

## Validation performed during this revision

- Full LaTeX project compiled using `latexmk -pdf -interaction=nonstopmode -halt-on-error article.tex` (current manuscript: 55 pages).
- No undefined references/citations or overfull-box warnings in final build.
- Rendered sample pages and inspected layout, including the profile table and the new machine appendix.
- Executed `python evidence/verify_example.py` on unchanged actual evidence; optimum 34, path and structural counts verified.
- No new Rocq kernel replay, extraction or machine-model validation; previous kernel evidence remains historical.

The `.zip` includes the complete article, new appendices, figures, references, original example data and verification script. The corresponding compiled `article.pdf` is also supplied separately.
