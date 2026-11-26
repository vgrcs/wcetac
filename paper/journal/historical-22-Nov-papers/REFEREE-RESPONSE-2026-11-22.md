# Response to independent referee report — WCETAC article

## Scope of this response

Compared the supplied repeated M1–M6 report against the **18-page** `wcetac-journal-publication-revision-2026-11-22.pdf`, its actual LaTeX, archived certificate, theorem correspondence and replay material. This is a point-by-point assessment of what the current source already establishes, not an assumption that repeated criticism necessarily refers to unchanged content. No Rocq definitions, theorems, certificate bytes or executable components were modified.

## Major concerns

| Referee issue | Existing manuscript/source evidence | Additional action in this revision | Status |
| --- | --- | --- | --- |
| **M1: capacity / nonterminal progress** | §5.1 already states **Checked round capacities**, with `n_ret <= (R+1)U+R`, `n_round <= 5 n_ret + 4`, a per-edge capacity check and mathematical proof; §7 already states **Nonterminal progress and exit** and uses it before constructing the terminal flow. `SOURCE-CORRESPONDENCE.md` identifies `CfgLRCountProjection.v`, `CfgRoundCapacity.v`, `CfgLRProgress.v`, `CfgLRMaximal.v`, `CfgLRFlow.v` and `CfgLRTerminalBound.v`. | Added explicit premises of the three-stage capacity transfer and nonterminal extension, including memory-profile coverage. | **Addressed at manuscript level**; independent kernel replay remains a separate reproducibility activity. |
| **M2: demonstrate machine-specific novelty** | §1 already distinguishes three machine/certificate interfaces; §6 explains why event-labelled preparation, graph references and origin charges refer to the same transition. Source register identifies `CfgLRGraph.v`, `CfgFlowBinding.v`, `LRResidualTiming.v`. | Kept the positive account and made the example more concrete. | **Addressed in the existing revision**, subject to referee judgment of significance. |
| **M3: running certificate fragment** | §2 already decodes entry `a0`, references `[1,2]`, dimensions `[0,1]`, and flow edges `(0,1,59,1)` and `(0,2,59,3)` from the archived accepted packet. | Added actual successor rows `a1` and `a2`: saved task serial/address/next PC, task phase, next-request counter, reference, edge dimension and timing cost. Added `ACTUAL-FIRST-ROUND.json` with the unabridged source fields. | **Strengthened**: the row-to-edge evidence is inspectable. Event labels are reconstructed by the formal machine/checker, not independently stored as free text in the wire packet. |
| **M4: public artifact** | Package already contains the frozen checkpoint ZIP, exact hashes, dependency lock, bootstrap commands, independent certificate decoder and source-to-theorem register. `ARTIFACT-REPRODUCTION.md` gives proof replay and source-consumer commands, with expected historical outputs. | Retained the files, clarified local archive status. | **Partially resolved**: technical package complete, **public stable URL/DOI still needs publication by the authors**; none invented. |
| **M5: closest formal work** | §10 already discusses RefinedProsa, Roux–Quinton–Boyer, verified min-plus computation, Tockman et al. and foundational ACC. | Preserved specific comparison of verified objects and service assumptions. | **Already addressed** in current source. |
| **M6: evaluation purposes** | §9 already gives six programs and a paragraph mapping each to evidence obligations, plus a separate LR countdown run with its own service parameters. | Added **Evidence exercised** to the table, showing the obligations adjacent to each case. | **Addressed in current and revised source**; test files and historical logs accompany the frozen artifact. |

## Mathematical source interfaces most relevant to the remaining audit

- **Execution counts to capacities:** `CfgProgressAccounting.v` / `cfg_checked_progress_bounds_retirement_observations`; `CfgRoundCounting.v` / `cfg_round_count_from_retirements`; `CfgLRCountProjection.v` / `cfg_lr_checked_round_capacity`; `CfgFlowCapacity.v` / `cfg_flow_capacity_checked`.
- **Event coherence and charged edges:** `CfgLRGraph.v` / `cfg_checked_prepared_timing_edge` and `cfg_checked_lr_edge_charge`; `CfgFlowBinding.v` / `cfg_timing_edge_flow`; `LRResidualTiming.v` / `lr_residual_zero_step`.
- **Terminal correctness:** `CfgLRProgress.v` / `cfg_lr_initialized_nonterminal_successor`; `CfgLRMaximal.v` / `cfg_lr_finite_maximal_is_exit`.
- **Final flow and WCET:** `CfgLRFlow.v` / `cfg_lr_trace_flow`; `CfgLRTerminalBound.v` / `cfg_lr_terminal_flow`, `cfg_lr_terminal_bound_indexed`; `CfgLRFinite.v` / `cfg_lr_finite_maximal_bound`.
- **Linear structural work:** `InvariantDetailedWork.v` / `invariant_detailed_refines`, `invariant_detailed_bound` proving `W_inv <= 3 + 5N + 3E` for counted structural operations.

These are locator names for the **frozen** formal implementation, not substitutes for the mathematical proofs in the article.

## Remaining publication decision

The article and local supplement can be distributed immediately. To satisfy M4 for public submission, the authors must publish the unmodified checkpoint and this source package under a stable identifier (for example, a versioned repository release deposited to an archival service), include exact URL/DOI in §9, and verify retrieval and replay from a clean machine. This action cannot be truthfully marked complete in the absence of a public archive.

## Verification performed for this edit

LaTeX compiled twice, resulting in an 18-page PDF with resolved references and no overfull boxes. The current proof sources and executable checker were not changed or freshly kernel-replayed; previous historical validation logs remain clearly identified as archived evidence.
