(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import AssemblyMemoryCFG AssemblyMemoryCFGTests AssemblyMemoryPotential
 AssemblyMemoryPotentialTests AssemblyMemoryProgress MemoryPipelineCountTests Invariant.
Import ListNotations.
Open Scope Z_scope.
Example memory_total_store_load_accepts :
 memory_total_check memory_cfg_test_problem memory_cfg_test_evidence [0;4] [] memory_test_offsets 2 [] 0=true.
Proof. reflexivity. Qed.
Example memory_one_counted_visit_with_progress_accepts :
 memory_total_check memory_cfg_test_problem memory_cfg_test_evidence [0] [] [(0,1);(4,0);(8,0)] 1 [(4,1)] 1=true.
Proof. reflexivity. Qed.
Example memory_unpaid_uncounted_step_rejected :
 memory_total_check memory_cfg_test_problem memory_cfg_test_evidence [0] [] [(0,1);(4,0);(8,0)] 1 [] 0=false.
Proof. reflexivity. Qed.
Definition memory_self_evidence : invariant_evidence memory_cfg_annotation :=
 {|annotation_count:=1;entry_reference:=0;
 annotation_at:=fun i=>nth_error[memory_cfg_test_initial] i;
 coverage_at:=fun i=>nth_error[[Some 0%nat;Some 0%nat;Some 0%nat;Some 0%nat]] i|}.
Example memory_self_zero_count_bound_accepts :
 memory_potential_check memory_count_self_problem memory_self_evidence [] [] [] 0=true.
Proof. reflexivity. Qed.
Example memory_self_termination_rejected :
 memory_total_check memory_count_self_problem memory_self_evidence [] [] [] 0 [] 0=false.
Proof. reflexivity. Qed.
