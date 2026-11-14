(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import AssemblyMemoryCFGTests AssemblyMemoryPotential.
Import ListNotations.
Open Scope Z_scope.
Definition memory_test_offsets := [(0,2);(4,1);(8,0)].
Example memory_store_load_bound_two :
 memory_potential_check memory_cfg_test_problem memory_cfg_test_evidence [0;4] [] memory_test_offsets 2=true.
Proof. reflexivity. Qed.
Example memory_understated_bound_rejected :
 memory_potential_check memory_cfg_test_problem memory_cfg_test_evidence [0;4] [] memory_test_offsets 1=false.
Proof. reflexivity. Qed.
Example memory_omitted_transition_rejected :
 memory_potential_check memory_cfg_test_problem memory_cfg_omitted [0;4] [] memory_test_offsets 2=false.
Proof. reflexivity. Qed.
Example memory_no_decrease_rejected :
 memory_potential_check memory_cfg_test_problem memory_cfg_test_evidence [0;4] [] [(0,2);(4,2);(8,0)] 2=false.
Proof. reflexivity. Qed.

From WcetProof Require Import RegisterIdentity Word32 WordMemory AssemblyValues AssemblyOrderValues
 AssemblyWordMemory AssemblyMemoryCFG.
Definition memory_wide_registers : register_file signed_interval := fun key=>
 if Nat.eqb key 1 then SignedInterval 0 10 else SignedInterval 0 0.
Definition memory_wide_value := OrderValue(ValueState 0 memory_wide_registers false) None None.
Definition memory_wide_annotation : memory_cfg_annotation := (memory_wide_value,[UninitializedWord]).
Definition memory_wide_store := WordMemoryInstruction R0 0 (WordStore R1).
Definition memory_wide_load := WordMemoryInstruction R0 0 (WordLoad R2).
Example memory_store_preserves_uncertain_register_potential :
 memory_access_delta [(R1,1)] memory_wide_store memory_wide_annotation memory_wide_annotation=0.
Proof. reflexivity. Qed.
Example memory_load_preserves_unwritten_register_potential :
 memory_access_delta [(R1,1)] memory_wide_load memory_wide_annotation memory_wide_annotation=0.
Proof. reflexivity. Qed.
Example memory_load_cancelling_coefficients_preserve_potential :
 memory_access_delta [(R2,2);(R2,-2);(R1,1)] memory_wide_load memory_wide_annotation memory_wide_annotation=0.
Proof. reflexivity. Qed.
From WcetProof Require Import Invariant.
Definition memory_wide_second : memory_cfg_annotation :=
 (memory_value_advance memory_wide_value,[InitializedWord(SignedInterval 0 10)]).
Definition memory_wide_final : memory_cfg_annotation :=
 (memory_value_load(fst memory_wide_second) R2 (SignedInterval 0 10),snd memory_wide_second).
Definition memory_wide_problem := MemoryCfgProblem memory_cfg_test_program 8 1 8 memory_wide_annotation.
Definition memory_wide_evidence : invariant_evidence memory_cfg_annotation :=
 {|annotation_count:=3;entry_reference:=0;
 annotation_at:=fun i=>nth_error[memory_wide_annotation;memory_wide_second;memory_wide_final] i;
 coverage_at:=fun i=>nth_error[[Some 1%nat];[Some 2%nat];[]] i|}.
Example memory_uncertain_register_affine_bound_accepts :
 memory_potential_check memory_wide_problem memory_wide_evidence [0;4] [(R1,1)] memory_test_offsets 12=true.
Proof. reflexivity. Qed.
