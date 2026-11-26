# WCETAC journal — source-faithful mathematical revision (26 November 2026)

**Status:** compiled, editable 49-page *working manuscript*, not a proof-system change or a final submission. Title: *From Accepted Certificates to Execution-Time Bounds: Mechanized WCET Certification under Shared-Resource Interference*.

## What is in this package

- `article.tex` and `article.pdf` — main journal source and rendered PDF.
- `appendices/expanded-mathematics.tex` — preserved original expanded mathematical material.
- `appendices/2026-semantics-and-example.tex` — new proof and technical exposition: source-defined round cases, explicit LR service premises, abstract-labelled successor and graph binding, terminal flow (with correct entry/exit balance), normalized LR envelope proof, incidence TU/integrality/strong duality, composed checker-cost theorem, measured certificate, premise register.
- `appendices/rocq-interfaces.tex`, `appendices/rocq_statements/` — verbatim historical 26 Rocq declarations and three later exact declarations (RR and LR constructive existence; timing label erasure). Later source identities in `appendices/LATER-DECLARATION-MANIFEST.json`.
- `figures/` — existing producer/consumer diagram and real 26 November source-CFG and timing-graph figures. Full timing graph is an electronic figure, not used at unreadable main-text scale.
- `evidence/` — independently supplied source example, raw and decoded certificate, actual annotation/transition tables, 31-edge selected LP path, negative replay record and exact arithmetic verifier.
- `ARTICLE-2026-11-26.diff` — unified main-article changes against the 22 November source found in the 26 November review ZIP.
- `REVISION-NOTES-2026-11-26.md` — scientific boundary and proof-dependency decisions.

## Example and verification

Source code: `evidence/countdown.s`. The LR model in `evidence/lr.model` uses theta = 1/2, rho = 1, request size 1. The decoded certificate has five value rows, 125 paired annotations, 126 flow vertices, 128 edges, integer edge capacity 59, and claimed graph optimum **34/1**. First two graph dimensions are A0→A1 hit (cost 1) and A0→A2 miss (cost 2). The 31-edge exact feasible primal path contains three cost-2 misses, plus 28 cost-1 edges.

Recalculate rational arithmetic and match the stored transition-table references:

```bash
python3 evidence/verify_example.py
```

This verifier uses only Python's standard library and checks all 126 flow balances, all 128 dual equalities, primal bounds, dual signs, the claimed objective, path continuity, and all 128 provided recomputed-transition table records against the decoded graph. It does **not** rerun the Rocq kernel or independently recompute the abstract transfer relation, nor is the selected LP path necessarily a concrete execution.

## Build

```bash
latexmk -pdf -interaction=nonstopmode -halt-on-error article.tex
```

The paper compiles with standard TeX Live and includes no new Rocq declarations or checker modifications. `article.pdf` was visually rendered/spot-checked. The old source bundle and proof-system checkpoints were not modified.

## Scope and epistemic status

The article is a **mathematical exposition of the existing `cfg_prepare`-based declared formal machine semantics**, not a new independently authoritative structural operational semantics. The original 22 November journal material remains mostly intact beyond the identified corrections and new 26 November material. New theorems in the paper are mathematical compositions or presentations; this revision **does not claim their statements were newly checked by Rocq**. The annotated newer Rocq theorem interfaces are transcribed from the 26 November review archive and previously audited proofs.

Generic LR soundness requires a full coherent resource contract, not only the scalar LR bound. The direct operational RR existence theorem uses different operational premises and does not prove an equivalence with the raw indexed LR contract. Physical processor correspondence, data-memory service, producer verification, joint multicore scheduling, and exact concrete WCET remain outside the claimed result.

The historical 37/1 example used **different** LR parameters (theta = 1, rho = 1/2). Do not confuse it with the 26 November 34/1 example (theta = 1/2, rho = 1).

## Evidence origin

The paper baseline, source, certificate, decoded example, diagrams and theorem sources come from `wcetac-cfg-timing-presentation-review-2026-11-26.zip` (provided by the user). Its previous closure audit and reproducibility results are historical; this manuscript revision makes no claim of a fresh clean Rocq build.
