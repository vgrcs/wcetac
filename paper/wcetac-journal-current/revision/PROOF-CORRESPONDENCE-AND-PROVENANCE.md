# Source correspondence for selected central results

The journal manuscript is a mathematical narrative. The extended mathematical proof text follows the validated service-parameterized technical account. The second appendix tier reproduces exact Rocq statements from the frozen source checkpoint, stopping at each declaration's terminating period; it does not claim to reproduce the proof scripts or all imported lemmas.

| Mathematical interface | Exact source declaration(s) | Scope |
|---|---|---|
| Checked certificate acceptance | `cfg_lr_check_finite`, `cfg_lr_finite_refines`; `cfg_source_lr_accepted_refines` | Typed check and source-byte bridge |
| Finite invariant closure | `cfg_checked_successors_contains`, `cfg_checked_reachability` | Local successor and reachability coverage |
| Traversal to timing capacity | `cfg_checked_round_capacity`, `cfg_lr_checked_round_capacity` | Round-accounting transfer and service trace erasure |
| Matching machine event | `cfg_prepared_labelled_contains`, `cfg_checked_prepared_timing_edge`, `cfg_checked_lr_edge_charge` | Prepared event, label, edge, service charge |
| Service cost accumulation | `lr_residual_gamma`, `lr_residual_zero_step` | Residual-time abstraction and timing ledger |
| Execution to flow | `cfg_lr_trace_flow` | Trace-specific feasible flow prefix |
| LP upper bound | `flow_dual_checked`, `checked_flow_dual_upper_bound` | Rational duality checking |
| Accepted certificate to WCET | `cfg_lr_finite_maximal_bound`, `memory_lr_finite_maximal_bound` | Formal LR service semantics; registered and memory profiles |
| RR model to LR | `rr_machine_service_embeds`, `machine_rr_trace_projects`, `cfg_rr_trace_projects` | Semantics-level service correspondence |
| RR exit and WCET | `cfg_rr_finite_maximal_is_exit`, `cfg_rr_finite_maximal_bound` | Selected-core RR instance |
| Structural checker cost | `invariant_detailed_refines`, `invariant_detailed_bound` | Work instrumentation refinement and count |

The full theorem names are source locators, not replacements for mathematical proofs. A theorem statement can include terms defined in imported modules; the replayable checkpoint supplies the complete context.

## Integrity and reproducibility

- The original 24-page technical account and its editable source ZIP are included unchanged under `technical-reference/`.
- The frozen 20 November 2026 Rocq proof checkpoint is included unchanged under `frozen-proof-checkpoint/`.
- `appendices/expanded-mathematics.tex` preserves the detailed mathematical proofs, with LaTeX reference namespaced, a historical figure removed, and a dated heading made neutral.
- `appendices/rocq_statements/*.v` contains complete declarations until their terminating period, copied from checkpoint source. The JSON manifest provides locations and SHA-256 of the entire original `.v` files.
- No new Rocq proof or kernel replay is claimed by this editorial revision. The included checkpoint provides the existing proof-validation records and reproduction guidance.
