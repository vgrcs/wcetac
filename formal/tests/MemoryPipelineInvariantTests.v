(* SPDX-License-Identifier: BSD-3-Clause
   Immutable local invariant validation with overlapping memory operations.
   These are pipeline coverage tests, not yet timing-certificate acceptance. *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import Invariant AssemblyMemoryCFG AssemblyMemoryCFGTests
 CollectingReification MemoryPipelineCollectingTests MemoryPipelineRoundTests
 MemoryPipelineClosure MemoryPipelineInvariant.
Import ListNotations.
Definition memory_pipeline_test_initial : memory_annotation :=
 (memory_cfg_test_initial,collecting_reify [0%Z;4%Z] memory_collecting_core).
Definition memory_pipeline_test_problem := MemoryLocalProblem memory_cfg_test_problem
 memory_round_test_model [0%Z;4%Z] 8 memory_pipeline_test_initial.
Definition memory_pipeline_test_second :=
 match memory_local_successors memory_pipeline_test_problem memory_pipeline_test_initial with
 |Some [Some a]=>a | _=>memory_pipeline_test_initial end.
Definition memory_pipeline_test_final :=
 match memory_local_successors memory_pipeline_test_problem memory_pipeline_test_second with
 |Some [Some a]=>a | _=>memory_pipeline_test_initial end.
Definition memory_pipeline_test_evidence : invariant_evidence memory_annotation :=
 {| annotation_count:=3;entry_reference:=0;
 annotation_at:=fun i=>nth_error [memory_pipeline_test_initial;memory_pipeline_test_second;memory_pipeline_test_final] i;
 coverage_at:=fun i=>nth_error [[Some 1%nat];[Some 2%nat];[]] i |}.
Example memory_pipeline_invariants_accept :
 memory_local_check memory_pipeline_test_problem memory_pipeline_test_evidence=true.
Proof. vm_compute. reflexivity. Qed.
Definition memory_pipeline_missing_load : invariant_evidence memory_annotation :=
 {| annotation_count:=3;entry_reference:=0;annotation_at:=annotation_at memory_pipeline_test_evidence;
 coverage_at:=fun i=>nth_error [[Some 1%nat];[];[]] i |}.
Example memory_pipeline_missing_load_rejected :
 memory_local_check memory_pipeline_test_problem memory_pipeline_missing_load=false.
Proof. vm_compute. reflexivity. Qed.

Definition memory_pipeline_cold_initial : memory_annotation :=
 (memory_cfg_test_initial,collecting_reify [0%Z;4%Z] memory_collecting_fetch).
Definition memory_pipeline_cold_problem := MemoryLocalProblem memory_cfg_test_problem
 memory_round_test_model [0%Z;4%Z] 8 memory_pipeline_cold_initial.

(* This deliberately nonterminating example must have an inductive invariant.
   Its existence must not be mistaken for an execution-count/termination bound. *)
From WcetProof Require Import AssemblyOrderSemantics AssemblyWordMemory RegisterIdentity.
Definition memory_pipeline_loop_image pc := if Z.eqb pc 0 then
 Some(MemoryCfgAccess(WordMemoryInstruction R0 0 (WordStore R1))) else if Z.eqb pc 4 then
 Some(MemoryCfgOrder(OrderBranch Always 0)) else None.
Definition memory_pipeline_loop_arch := MemoryCfgProblem memory_pipeline_loop_image 8 1 8 memory_cfg_test_initial.
Definition memory_pipeline_loop_problem := MemoryLocalProblem memory_pipeline_loop_arch
 memory_round_test_model [0%Z;4%Z] 8 memory_pipeline_cold_initial.
