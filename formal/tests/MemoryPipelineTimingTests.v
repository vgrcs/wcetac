(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import QArith List.
From WcetProof Require Import MachineRoundCore AssemblyMemoryCFGTests MemoryPipelineRoundTests
 MemoryPipelineRound MemoryPipelineTiming CollectingTimedRound LocalRoundTiming.
Import ListNotations.
Local Open Scope Q_scope.

(* The overlapping store and load perform one simultaneous round, not the sum
   of separate per-instruction durations. No instruction-cache access is issued. *)
Example memory_overlap_label :
 match memory_round_test_first with
 |RoundCoreSuccess(_,prepared)=>machine_local_prepared_label prepared
 |_=>LocalCacheMiss end=LocalNoAccess.
Proof. reflexivity. Qed.
Example memory_overlap_timed_completion :
 exists after events,
 memory_completed_update memory_cfg_test_problem memory_round_test_model 3
 (memory_round_test_state,memory_round_test_core) 7 LocalNoAccess events after 8.
Proof.
 assert(H:exists next prepared,
 memory_pipeline_prepare memory_cfg_test_problem memory_round_test_model
 memory_round_test_state memory_round_test_core=RoundCoreSuccess(next,prepared) /\
 machine_local_prepared_label prepared=LocalNoAccess).
 { eexists; eexists; split; reflexivity. }
 destruct H as [next [prepared [Hp Hl]]].
 exists(next,machine_round_prepared_after prepared),(machine_round_prepared_events prepared).
 rewrite <-Hl. eapply MemoryCompletedUpdate; [exact Hp|rewrite Hl;change(local_round_step 3 7 LocalNoAccess (7+1));constructor].
Qed.
Example memory_overlap_charge :
 local_round_charge 3
 (match memory_round_test_first with RoundCoreSuccess(_,prepared)=>machine_local_prepared_label prepared|_=>LocalCacheMiss end)==1.
Proof. reflexivity. Qed.
