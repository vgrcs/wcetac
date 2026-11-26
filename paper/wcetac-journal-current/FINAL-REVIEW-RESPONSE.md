# WCETAC — Mathematical machine-proof completion (26 November 2026)

## Basis and scope

Editorial revision of `WCETAC-journal-reviewed-mathematics-2026-11-26-source.zip` (55-page manuscript) in response to the detailed 26 November review supplied in the conversation. The full editable manuscript and its new mathematical appendices were available and rebuilt; the review had previously lacked those appendices. The mathematical source correspondence was checked against `formal/theories/*.v` from `wcetac-proof-chain-closure-review-2026-11-25.zip`.

This is a **manuscript-only** intervention. It introduces no Rocq theorem, changes no `.v` source, makes no new machine reference semantics, and makes no new assertion of hardware/RTL conformity. Source comparison is not a fresh Rocq kernel replay. Numerical example verification is not a machine-soundness proof.

## Resolution of the three remaining substantive items

### 1. Lemma P.2 — five-round accounting

Replaced reliance on the named distance result with explicit mathematical lemmas for (i) advancement of the oldest live task on a retirement-free completed round, (ii) the rank inequality `m + rank(oldest) <= 3`, and (iii) empty-pipeline refill followed by a live-task distance bound. The proof covers MissFI→DI, DI→EX including oldest selection, data/CPSR hazards and branch selection, EX→MEM using saved results, and MEM retirement; it also explains why no younger task can retire or flush the oldest in a successful no-retirement round. The finite-trace bound `n_round <= 5*n_ret + 4` is then derived by five-round decomposition. No fairness assumption was introduced: the hypothesis is already a finite trace of **completed** rounds.

Source correspondence: `MachineRoundOrdering.machine_round_phase_rank`, `CfgOldestProgress.cfg_oldest_phase_dominates`, `cfg_oldest_di_selected`, `cfg_oldest_di_dependencies_clear`, `cfg_oldest_flags_clear`, `cfg_oldest_nonmem_prepare_advances`, `cfg_surviving_oldest_stays_oldest`; `CfgEmptyProgress.cfg_empty_successful_update_refills`, `cfg_nonempty_cursor_has_oldest`; `CfgRetirementDistance.cfg_oldest_retirement_free_distance`, `cfg_nonterminal_retirement_free_distance`; `CfgRoundCounting.cfg_round_count_from_retirements`.

### 2. Lemma P.3 — full labelled collecting containment

Added distinct component lemmas and proofs for must-cache hit/miss alternatives and updating; shape-exact arbitration and held/saved operand containment; buffered arithmetic/comparison/branch execution and architectural commitment; and one **joint** product/publication witness for issue and all three slots. The combined lemma establishes a **single** matching abstract successor with its correctly paired Hit/Miss/NoAccess label for any represented supported normalized state, including states not reachable from the program's initial state. No arbitrary concrete register values are enumerated: intervals enclose concrete evaluations; cache uncertainty is the finite branch point.

Source correspondence: `CollectingCache.collecting_cache_access_contains`; `CollectingSlots.collecting_reuse_index_contains`, `collecting_decode_index_contains`, `collecting_advance_slot_contains`; `CollectingComparisonStages.collecting_comparison_stage_contains`; `BranchDecodeValues.branch_value_targets_contains`; `CfgCollectingSound.acfg_issue_contains`, `acfg_branch_stage_contains`, `acfg_slot_contains`, `acfg_retirements_contains`, `acfg_assemble_contains`, `acfg_prepare_contains`; `CfgTimingCoverage.cfg_prepared_timing_contains`.

### 3. P.5 — canonical occurrence normalization

Defined the finite support `S(q) = [nextIssue] ++ [live occurrence numbers]`, the source's exact rank map `nu_q(n) = length(filter (fun x => x < n) S(q))`, the field-wise rename, and the fresh-name extension `f^+(n) = f(n)` for `n <= nextIssue` and `f(nextIssue) + n-nextIssue` above. Added mathematical proofs of support-order/injectivity, commuting preparation and publication, canonicalized successor equality, and timing-label invariance. Clarified that the saved issue address, sequential PC, request counter and external LR history are distinct from a dynamic occurrence serial.

Source correspondence: `MachineOwnership.occurrence_rank`; `MachineOccurrenceNames.round_naming_support`, `round_canonical_names`, `round_canonical_order`; `MachineOccurrenceArbitration.round_extend_names`; `MachineOccurrenceTransition.round_rename_prepared`, `round_rename_prepare`; `CfgOccurrenceNames.cfg_rename_prepare`, `cfg_normalize_prepare`, `cfg_normalize_architecture`; `CfgCanonical.cfg_normalize_rename`, `cfg_normalized_successor`; `CfgTimingCoverage.cfg_rename_timing_label`, `cfg_normalized_successor_timing`; `CollectingNormalized.collecting_normalize_contains`.

## Additional corrections

- **Task record:** now displays occurrence `(serial, saved issue address)` and a *separate* sequential PC, as distinct preserved fields.
- **Appendix A:** explicitly restricts count/potential/rank descent to architectural instruction steps; machine rounds may stutter architecturally and are handled by retirement projection and five-round accounting.
- **Main Proposition 6.1:** the local paired-round containment obligation now applies to any represented supported admitted normalized state with register/core and freshness preconditions, not just initialized states. Initialization remains a global reachability condition.
- **Appendix M:** explicitly distinguishes retained structural/query budgets (`cfg_lr_diagnostic_budget`) from operation prices (`ConsumerCompleteCosts`, `ConsumerCompleteBounds`). No unconditional linear byte-complexity or wall-time claim is made.

## Validation

- Built the complete LaTeX project with `latexmk -pdf -interaction=nonstopmode -halt-on-error`; generated **61-page PDF**, no unresolved citations/labels and no overfull boxes in the final log.
- Inspected a contact sheet of representative pages and rendered detailed proof pages to check formulas, line breaks and figures.
- Ran unmodified `evidence/verify_example.py`: **5 value annotations, 125 paired annotations, 128 timing edges, 126 vertices, 31-edge selected primal path and exact rational primal–dual optimum 34**; all 128 recomputed transition rows match.
- Rechecked that only the manuscript's main `article.tex` and the three mathematical appendix files were modified relative to the supplied R2 source baseline. Any old R2 SHA manifest refers to the historical R2 baseline and is not a manifest of this revision.

## Scientific qualification

The report now gives conventional case-based mathematical explanations of the source-defined machine layer. It does **not** establish a newly independent processor semantics, nor mechanically replay every referenced Rocq proof. Its mathematical hypotheses retain supported instruction, well-formed/structurally admitted core, coherent saved registers, canonical freshness and successful abstract/concrete preparation; external LR coherence remains a separate contract. This is the final *editorial* response to the requested three omissions, not a claim that their source-based abstraction is universally correct for unmodeled hardware.

The remaining next review should check only the correspondence between these new mathematical component cases and the exact source hypotheses. A new formal proof is not warranted unless that independent comparison reveals a specific missing implication.
