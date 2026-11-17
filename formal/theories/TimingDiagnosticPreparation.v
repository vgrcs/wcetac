(* SPDX-License-Identifier: BSD-3-Clause
   Account for immutable timing-edge construction and row-index generation.
   Keep row checking and preparation counters separately observable. *)
From Stdlib Require Import List Arith Bool Lia.
From WcetProof Require Import Flow Invariant LabelledFlowArray TableConstructionWork
 CfgComponentResult MemoryPipelineDiagnostic TimingInstanceWork FlowCheckWork.
Local Open Scope nat_scope.
Lemma timing_edges_work_reference graph :
 fst(finite_table_build_work(flow_edges graph))=labelled_flow_edges graph.
Proof. rewrite finite_table_build_work_reference;reflexivity. Qed.
Definition cfg_timing_result_prepared p evidence delay graph project dimensions :=
 let built:=finite_table_build_work(flow_edges graph) in
 match fst built with
 |None=>((CfgComponentUnknown CfgAllocation,1),snd built)
 |Some edges=>
 if Nat.eqb(project(entry_reference evidence))(flow_entry graph) then
 let indices:=flow_vertex_indices 0(annotation_count evidence) in
 let rows:=cfg_timing_rows_work p evidence delay graph edges project dimensions (fst indices) in
 ((if fst rows then CfgComponentValid else CfgComponentInvalid CfgTiming,S(snd rows)),
 snd built+snd indices)
 else ((CfgComponentInvalid CfgTiming,1),snd built) end.
Theorem cfg_timing_result_prepared_reference p evidence delay graph project dimensions :
 fst(cfg_timing_result_prepared p evidence delay graph project dimensions)=
 cfg_timing_result_work p evidence delay graph project dimensions.
Proof.
 unfold cfg_timing_result_prepared,cfg_timing_result_work.
 rewrite timing_edges_work_reference,flow_vertex_indices_exact;cbn [fst snd].
 destruct(labelled_flow_edges graph);[|reflexivity].
 destruct(Nat.eqb _ _);reflexivity.
Qed.
Theorem cfg_timing_preparation_bound p evidence delay graph project dimensions :
 snd(cfg_timing_result_prepared p evidence delay graph project dimensions)<=
 5*flow_size graph+annotation_count evidence+4.
Proof.
 unfold cfg_timing_result_prepared.
 pose proof(finite_table_build_work_bound flow_edge (flow_edges graph)) as H.
 destruct(fst(finite_table_build_work(flow_edges graph)));[|cbn [snd];unfold flow_size;lia].
 destruct(Nat.eqb _ _);[rewrite flow_vertex_indices_exact|];cbn [snd];unfold flow_size;lia.
Qed.
Print Assumptions cfg_timing_result_prepared_reference.
Print Assumptions cfg_timing_preparation_bound.
Definition memory_timing_result_prepared p evidence delay graph project dimensions :=
 let built:=finite_table_build_work(flow_edges graph) in
 match fst built with
 |None=>((CfgComponentUnknown CfgAllocation,1),snd built)
 |Some edges=>
 if Nat.eqb(project(entry_reference evidence))(flow_entry graph) then
 let indices:=flow_vertex_indices 0(annotation_count evidence) in
 let rows:=memory_timing_rows_work p evidence delay graph edges project dimensions (fst indices) in
 ((if fst rows then CfgComponentValid else CfgComponentInvalid CfgTiming,S(snd rows)),
 snd built+snd indices)
 else ((CfgComponentInvalid CfgTiming,1),snd built) end.
Theorem memory_timing_result_prepared_reference p evidence delay graph project dimensions :
 fst(memory_timing_result_prepared p evidence delay graph project dimensions)=
 memory_timing_result_work p evidence delay graph project dimensions.
Proof.
 unfold memory_timing_result_prepared,memory_timing_result_work.
 rewrite timing_edges_work_reference,flow_vertex_indices_exact;cbn [fst snd].
 destruct(labelled_flow_edges graph);[|reflexivity].
 destruct(Nat.eqb _ _);reflexivity.
Qed.
Theorem memory_timing_preparation_bound p evidence delay graph project dimensions :
 snd(memory_timing_result_prepared p evidence delay graph project dimensions)<=
 5*flow_size graph+annotation_count evidence+4.
Proof.
 unfold memory_timing_result_prepared.
 pose proof(finite_table_build_work_bound flow_edge (flow_edges graph)) as H.
 destruct(fst(finite_table_build_work(flow_edges graph)));[|cbn [snd];unfold flow_size;lia].
 destruct(Nat.eqb _ _);[rewrite flow_vertex_indices_exact|];cbn [snd];unfold flow_size;lia.
Qed.
Print Assumptions memory_timing_result_prepared_reference.
Print Assumptions memory_timing_preparation_bound.
