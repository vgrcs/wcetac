(* SPDX-License-Identifier: BSD-3-Clause
   Bounds for executable timing diagnostics. Edge-array construction is a
   separate preparation cost, not hidden in the row-invocation metric. *)
From Stdlib Require Import List Arith Lia Bool.
From WcetProof Require Import Invariant Flow LabelledFlowArray TimingRowsWork
 TimingInstanceWork CfgComponentResult MemoryPipelineDiagnostic.
Local Open Scope nat_scope.
Theorem cfg_timing_result_work_bound p evidence delay graph project dimensions :
 snd (cfg_timing_result_work p evidence delay graph project dimensions) <=
 2 + 10 * annotation_count evidence + 8 *
 fold_right (fun source total => timing_dimensions_size dimensions source+total) 0 (seq 0 (annotation_count evidence)).
Proof.
 unfold cfg_timing_result_work.
 destruct (labelled_flow_edges graph) as [edges|]; [|cbn; lia].
 destruct (Nat.eqb (project (entry_reference evidence)) (flow_entry graph)); [|cbn; lia].
 pose proof (cfg_timing_rows_work_bound p evidence delay graph edges project dimensions (seq 0 (annotation_count evidence))) as H.
 rewrite length_seq in H; cbn [snd]; lia.
Qed.
Print Assumptions cfg_timing_result_work_bound.
Theorem memory_timing_result_work_bound p evidence delay graph project dimensions :
 snd (memory_timing_result_work p evidence delay graph project dimensions) <=
 2 + 10 * annotation_count evidence + 8 *
 fold_right (fun source total => timing_dimensions_size dimensions source+total) 0 (seq 0 (annotation_count evidence)).
Proof.
 unfold memory_timing_result_work.
 destruct (labelled_flow_edges graph) as [edges|]; [|cbn; lia].
 destruct (Nat.eqb (project (entry_reference evidence)) (flow_entry graph)); [|cbn; lia].
 pose proof (memory_timing_rows_work_bound p evidence delay graph edges project dimensions (seq 0 (annotation_count evidence))) as H.
 rewrite length_seq in H; cbn [snd]; lia.
Qed.
Print Assumptions memory_timing_result_work_bound.
