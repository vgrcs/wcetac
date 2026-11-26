# WCETAC journal mathematical-to-Rocq correspondence

All mathematical statements are proved in the article using defined
concepts; this index identifies the supporting formal interfaces. It is
not used as a premise for those mathematical arguments. The frozen
checkpoint is included with the delivered sources.

| Mathematical interface | Frozen Rocq theorem(s) | Exact role |
|---|---|---|
| Typed acceptance | `CfgLRFinite.v`: `cfg_lr_check_finite`, `cfg_lr_finite_refines` | `Some B` exposes typed, model-bound checking components |
| Source/model binding | `LRBoundWire.v`: `cfg_lr_bound_bytes_refines`; `CfgAssemblyCheck.v`: `cfg_source_lr_accepted_refines` | Source bytes and independently specified model bind to typed acceptance |
| Structural closure | `CfgCheckedInvariant.v`: `cfg_checked_successors_contains`, `cfg_checked_reachability` | Reachable machine configurations are covered by checked finite rows |
| Potential/rank and retirements | `CfgProgressAccounting.v`: `cfg_checked_progress_bounds_retirement_observations` | All retirement observations satisfy the source-level bound `(cap+1)*upper+cap` |
| Pipeline rounds | `CfgRoundCounting.v`: `cfg_round_count_from_retirements`; `CfgRoundCapacity.v`: `cfg_checked_round_capacity` | `rounds <= 5*retirements+4`; combined checked upper bound |
| LR-to-structural count projection | `CfgLRCountProjection.v`: `cfg_lr_count_projection`, `cfg_lr_checked_round_capacity` | Same architectural/pipeline observations admit an auxiliary local zero-delay count proof |
| Capacity scan | `CfgFlowCapacity.v`: `cfg_flow_capacity_checked` | Every checked graph capacity dominates the global round bound |
| Event-paired successor | `CfgLRGraph.v`: `cfg_checked_prepared_timing_edge`, `cfg_checked_lr_edge_charge` | The generated request, covered target, flow graph edge and time charge share the prepared machine step |
| Cumulative service | `LRResidualTiming.v`: `lr_residual_zero_step` | Zero-residual origin bounds the actual service clock and envelope |
| Trace-to-flow | `CfgLRFlow.v`: `cfg_lr_trace_flow` | Induction builds timing flow from the same machine trace |
| Terminal flow and cap | `CfgLRTerminalBound.v`: `cfg_lr_terminal_flow`, `cfg_lr_terminal_bound_indexed` | Exit flow meets LP constraints and dominates elapsed time |
| Nonterminal extension | `CfgLRProgress.v`: `cfg_lr_initialized_nonterminal_successor`; `CfgLRMaximal.v`: `cfg_lr_finite_maximal_is_exit` | The presence of an instruction gives a next LR round; maximality establishes drained exit |
| Rational LP checking | `Flow.v`: `checked_flow_dual_upper_bound`, `checked_flow_sound`; `FlowArray.v`: `checked_flow_indexed_bounds_completed_path` | Exact rational weak duality bounds any feasible execution flow |
| Generic WCET bound | `CfgLRFinite.v`: `cfg_lr_finite_maximal_bound`, `memory_lr_finite_maximal_bound` | Typed acceptance, initial containment and semantic execution imply exit + bound |
| RR example | `RoundRobinMachineService.v`: `rr_machine_service_embeds`; `MachineRoundRobin.v`: `machine_rr_trace_projects`; `CfgRoundRobinFinite.v`: `cfg_rr_finite_maximal_bound` | Formal resource service and trace correspondence instantiate the LR argument |
| Invariant checker complexity | `InvariantDetailedWork.v`: `invariant_detailed_refines`, `invariant_detailed_bound` | Instrumented result equals standard checker; counted structural work at most `3+5N+3E` |
| Whole-consumer operation work | `ConsumerCompleteBounds.v`: `cfg_whole_complete_bound`, `memory_source_lr_whole_complete_bound` | Additional operation-cost bounds under declared cost parameters |

The archive's mathematical representation results and LR Galois
adjunctions are preserved in the separate validated technical reference.
The static structural worklist contains architectural, cache and pipeline
states; the LR ledger is accumulated along event-labelled executions.

The manuscript's `Valid` predicate is a mathematical conjunction used for
exposition and has no single similarly named declaration in the formal
source. The frozen theorem statements retain their exact initial, profile,
model and service hypotheses.

## Worked certificate successor and timing-edge linkage

The accepted source-bound LR countdown packet has SHA-256
`ab2a509a1c2c775b736f26b065dfe7bd625a3d6e3a23bba1bcdc621a02f370ae`.
Its entry row `a0` references target rows `[1,2]` with edge dimensions `[0,1]`.
Rows `a1` and `a2` both contain first task serial `0` at saved address `0`, next PC `4`, fetch PC `4` and next-issue counter `1`; row `a1` has phase `1` and next-request counter `0`, row `a2` phase `0` and next-request counter `1`.
The checked dimensions select flow edges `(0,1,59,1)` and `(0,2,59,3)`.
The mathematical event correspondence is established by `CfgLRGraph.v` / `cfg_checked_prepared_timing_edge` and `cfg_checked_lr_edge_charge`, using the labelled preparation of the actual machine. The wire format supplies the source and target evidence; its labels are semantically reconstructed by the checker.
The full decoded annotation data is provided in `supplement/countdown-witness/ACTUAL-FIRST-ROUND.json` for independent inspection.
