(* SPDX-License-Identifier: BSD-3-Clause
   Timing-domain invocation budgets retained through table preparation and
   original entry checks. No additional successor or charge evaluation. *)
From Stdlib Require Import List Bool Arith Lia QArith.
From WcetProof Require Import TimingOperationWork TimingDetailedWork TimingRowsWork
 TimingDiagnosticPreparation TimingInstanceWork CfgComponentResult Invariant Flow
 TableConstructionWork FlowCheckWork CfgLocalClosure CfgTimingCoverage
 MemoryPipelineClosure MemoryPipelineTimingCoverage LocalRoundTiming.
Local Open Scope nat_scope.
Definition timing_result_detailed {A L}successors terminal(charge:L->Q)(evidence:invariant_evidence A)graph project dimensions :=
 let built:=finite_table_build_work(flow_edges graph)in
 match fst built with
 |None=>(((CfgComponentUnknown CfgAllocation,1),snd built),timing_operation_zero)
 |Some edges=>if Nat.eqb(project(entry_reference evidence))(flow_entry graph)then
 let indices:=flow_vertex_indices 0(annotation_count evidence)in
 let rows:=timing_rows_detailed successors terminal charge evidence edges project(flow_exit graph)dimensions(fst indices)in
 (((if fst(fst rows)then CfgComponentValid else CfgComponentInvalid CfgTiming,S(snd(fst rows))),snd built+snd indices),snd rows)
 else(((CfgComponentInvalid CfgTiming,1),snd built),timing_operation_zero)end.
Definition cfg_timing_detailed p evidence delay graph project dimensions :=
 timing_result_detailed(cfg_local_timing_successors p)(cfg_local_terminal p)(local_round_charge delay)evidence graph project dimensions.
Definition memory_timing_detailed p evidence delay graph project dimensions :=
 timing_result_detailed(memory_local_timing_successors p)(memory_local_terminal p)(local_round_charge delay)evidence graph project dimensions.
Theorem cfg_timing_detailed_reference p evidence delay graph project dimensions :
 fst(cfg_timing_detailed p evidence delay graph project dimensions)=cfg_timing_result_prepared p evidence delay graph project dimensions.
Proof.
 unfold cfg_timing_detailed,timing_result_detailed,cfg_timing_result_prepared,cfg_timing_rows_work.
 destruct(fst(finite_table_build_work(flow_edges graph)));[|reflexivity].
 destruct(Nat.eqb _ _);[|reflexivity].
 cbn [fst];rewrite timing_rows_detailed_reference;reflexivity.
Qed.
Theorem memory_timing_detailed_reference p evidence delay graph project dimensions :
 fst(memory_timing_detailed p evidence delay graph project dimensions)=memory_timing_result_prepared p evidence delay graph project dimensions.
Proof.
 unfold memory_timing_detailed,timing_result_detailed,memory_timing_result_prepared,memory_timing_rows_work.
 destruct(fst(finite_table_build_work(flow_edges graph)));[|reflexivity].
 destruct(Nat.eqb _ _);[|reflexivity].
 cbn [fst];rewrite timing_rows_detailed_reference;reflexivity.
Qed.
Definition timing_operation_budget prices {A}(evidence:invariant_evidence A)dimensions :=
 (timing_successors prices+timing_terminals prices)*annotation_count evidence+
 timing_charges prices*fold_right(fun source total=>timing_dimensions_size dimensions source+total)0(seq 0(annotation_count evidence)).
Theorem timing_result_detailed_cost_bound prices A L successors terminal(charge:L->Q)(evidence:invariant_evidence A)graph project dimensions :
 timing_operation_cost prices(snd(timing_result_detailed successors terminal charge evidence graph project dimensions))<=
 timing_operation_budget prices evidence dimensions.
Proof.
 unfold timing_result_detailed.
 destruct(fst(finite_table_build_work(flow_edges graph)));[|rewrite timing_operation_cost_zero;apply Nat.le_0_l].
 destruct(Nat.eqb _ _);[|rewrite timing_operation_cost_zero;apply Nat.le_0_l].
 rewrite flow_vertex_indices_exact;cbn [fst snd].
 pose proof(timing_rows_detailed_cost_bound prices A L successors terminal charge evidence a project(flow_exit graph)dimensions(seq 0(annotation_count evidence)))as H.
 rewrite length_seq in H;exact H.
Qed.
Print Assumptions cfg_timing_detailed_reference.
Print Assumptions memory_timing_detailed_reference.
Print Assumptions timing_result_detailed_cost_bound.
