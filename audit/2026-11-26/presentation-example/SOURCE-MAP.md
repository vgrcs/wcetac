# Worked example correspondence

Paths below are relative to the repository root included in the review ZIP.
The source declarations and complete proofs accompany this map; the map is
not itself a proof. The main November 25 audit contains exact theorem types,
assumptions and dependencies for public acceptance results.

| Explanation | Implemented definition / proved result |
|---|---|
| Producer value/count search and collecting worklist | formal/runtime/cfg_producer.ml: produce; cfg_order_search is derived from assembly_order_search.ml |
| GLPK network and rational witness proposal | formal/runtime/cfg_glpk.py; cfg_producer_common.ml: solve_glpk |
| Paired annotation, order and derived successors | CfgLocalClosure.v: cfg_annotation, cfg_annotation_included, cfg_local_successors |
| Abstract semantics covering a round | CfgTimingCoverage.v: cfg_prepared_timing_contains, cfg_completed_update_timing_contains |
| Labels decorate the same structural successors | CfgTimingCoverage.v: cfg_local_timing_successors, cfg_timing_successor_projection |
| Must-cache absence allows both outcomes | CollectingCache.v: collecting_cache_outcomes, collecting_cache_access_contains |
| All represented-state inclusion | CfgLocalClosure.v: cfg_annotation_included_contains |
| Fixed-point induction from local checks | Invariant.v: check_invariant_sound; CfgCheckedInvariant.v |
| Per-output references and edge charge | LabelledFlow.v: labelled_flow_outputs_ok, labelled_flow_edge_ok |
| Entry/exit mapping and graph projection | CfgFlowBinding.v: cfg_flow_binding_ok, cfg_terminal_execution_flow |
| Potential / uncounted progress | AssemblyOrderPotential.v; AssemblyOrderTermination.v |
| Capacity K | CfgRoundCapacity.v: cfg_total_round_capacity, cfg_checked_round_capacity; CfgFlowCapacity.v |
| Local label charge | LocalRoundTiming.v: local_round_charge |
| LR label charge | LRLabelCharges.v: lr_label_delay, lr_label_charge_exact |
| Path-side clock and envelope relation | LRResidualTiming.v: lr_residual_gamma, lr_residual_zero_step |
| LR round/graph accounting | CfgLRGraph.v: cfg_checked_lr_edge_charge |
| Coherent raw resource correspondence | CfgLRResourceRefinement.v: cfg_resource_to_cfg |
| Exact LP inequalities | Flow.v; FlowArray.v: checked_flow_indexed_sound |
| Independent integrality corollary | FlowArrayIntegral.v: checked_flow_indexed_has_integral_optimum |
| Local constructive source result | CfgSourceBlocking.v: cfg_source_blocking_terminates_within_bound |
| LR raw constructive result | CfgLRResourceExistence.v: cfg_resource_finite_exists_and_bounded |
| RR constructive result | CfgRoundRobinExistence.v: cfg_rr_finite_exists_and_bounded |

All named `.v` files reside under formal/theories/. Modules often have fragment-
level historical introductory comments; use the current public theorem chain
and its precise hypotheses to determine the integrated scope.

Do not treat the numeric accepted example as an execution-existence proof.
Runtime LR acceptance checks semantic evidence under the independently selected
parameters; external resource behavior is supplied by the corresponding theorem's
assumptions or by the proved operational RR instance, not certified by this run.
