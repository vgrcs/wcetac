(* SPDX-License-Identifier: BSD-3-Clause
   Shared timing-row accounting instantiated for both supported CFG profiles. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import Invariant Flow LocalRoundTiming
 CfgLocalClosure CfgTimingCoverage MemoryPipelineTimingCoverage MemoryPipelineClosure CfgFlowArrayBinding MemoryFlowArrayBinding
 LabelledFlowWork TimingRowsWork CountListWork.
Local Open Scope nat_scope.
Definition cfg_timing_rows_work p evidence delay g edges project dimensions indices :=
 timing_rows_work (cfg_local_timing_successors p) (cfg_local_terminal p)
 (local_round_charge delay) evidence edges project (flow_exit g) dimensions indices.
Theorem cfg_timing_row_work_reference p evidence delay g edges project dimensions source :
 fst (timing_row_work (cfg_local_timing_successors p) (cfg_local_terminal p)
 (local_round_charge delay) evidence edges project (flow_exit g) dimensions source) =
 cfg_flow_array_row_ok p evidence delay g edges project dimensions source.
Proof.
 unfold timing_row_work,cfg_flow_array_row_ok.
 destruct (bounded_annotation evidence source) as [a|],(coverage_at evidence source) as [refs|],(dimensions source) as [dims|]; try reflexivity.
 destruct (cfg_local_timing_successors p a); [|reflexivity].
 cbn [fst]; now rewrite labelled_flow_outputs_work_reference.
Qed.
Theorem cfg_timing_rows_work_reference p evidence delay g edges project dimensions indices :
 fst (cfg_timing_rows_work p evidence delay g edges project dimensions indices) =
 forallb (cfg_flow_array_row_ok p evidence delay g edges project dimensions) indices.
Proof.
 unfold cfg_timing_rows_work,timing_rows_work; rewrite count_list_check_reference.
 induction indices as [|source rest IH]; [reflexivity|].
 cbn [forallb]; rewrite cfg_timing_row_work_reference,IH; reflexivity.
Qed.
Theorem cfg_timing_rows_work_bound p evidence delay g edges project dimensions indices :
 snd (cfg_timing_rows_work p evidence delay g edges project dimensions indices) <=
 1+10*List.length indices+8*fold_right (fun source total => timing_dimensions_size dimensions source+total) 0 indices.
Proof. apply timing_rows_work_bound. Qed.
Print Assumptions cfg_timing_rows_work_reference.
Print Assumptions cfg_timing_rows_work_bound.
Definition memory_timing_rows_work p evidence delay g edges project dimensions indices :=
 timing_rows_work (memory_local_timing_successors p) (memory_local_terminal p)
 (local_round_charge delay) evidence edges project (flow_exit g) dimensions indices.
Theorem memory_timing_row_work_reference p evidence delay g edges project dimensions source :
 fst (timing_row_work (memory_local_timing_successors p) (memory_local_terminal p)
 (local_round_charge delay) evidence edges project (flow_exit g) dimensions source) =
 memory_flow_array_row_ok p evidence delay g edges project dimensions source.
Proof.
 unfold timing_row_work,memory_flow_array_row_ok.
 destruct (bounded_annotation evidence source) as [a|],(coverage_at evidence source) as [refs|],(dimensions source) as [dims|]; try reflexivity.
 destruct (memory_local_timing_successors p a); [|reflexivity].
 cbn [fst]; now rewrite labelled_flow_outputs_work_reference.
Qed.
Theorem memory_timing_rows_work_reference p evidence delay g edges project dimensions indices :
 fst (memory_timing_rows_work p evidence delay g edges project dimensions indices) =
 forallb (memory_flow_array_row_ok p evidence delay g edges project dimensions) indices.
Proof.
 unfold memory_timing_rows_work,timing_rows_work; rewrite count_list_check_reference.
 induction indices as [|source rest IH]; [reflexivity|].
 cbn [forallb]; rewrite memory_timing_row_work_reference,IH; reflexivity.
Qed.
Theorem memory_timing_rows_work_bound p evidence delay g edges project dimensions indices :
 snd (memory_timing_rows_work p evidence delay g edges project dimensions indices) <=
 1+10*List.length indices+8*fold_right (fun source total => timing_dimensions_size dimensions source+total) 0 indices.
Proof. apply timing_rows_work_bound. Qed.
Print Assumptions memory_timing_rows_work_reference.
Print Assumptions memory_timing_rows_work_bound.
