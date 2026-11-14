(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity Word32 WordMemory AssemblyValues AssemblyOrderValues
 AssemblyWordMemory AssemblyMemoryCFG Invariant.
Import ListNotations.
Open Scope Z_scope.
Definition memory_cfg_test_value := OrderValue
 (ValueState 0 (fun key=>if Nat.eqb key 1 then SignedInterval 5 5 else SignedInterval 0 0) false) None None.
Definition memory_cfg_test_initial : memory_cfg_annotation := (memory_cfg_test_value,[UninitializedWord]).
Definition memory_cfg_test_second : memory_cfg_annotation :=
 (memory_value_advance memory_cfg_test_value,[InitializedWord(SignedInterval 5 5)]).
Definition memory_cfg_test_final : memory_cfg_annotation :=
 (memory_value_load (fst memory_cfg_test_second) R2 (SignedInterval 5 5),snd memory_cfg_test_second).
Definition memory_cfg_test_program pc := if Z.eqb pc 0 then
 Some(MemoryCfgAccess(WordMemoryInstruction R0 0 (WordStore R1))) else if Z.eqb pc 4 then
 Some(MemoryCfgAccess(WordMemoryInstruction R0 0 (WordLoad R2))) else None.
Definition memory_cfg_test_problem := MemoryCfgProblem memory_cfg_test_program 8 1 8 memory_cfg_test_initial.
Definition memory_cfg_test_evidence : invariant_evidence memory_cfg_annotation :=
 {| annotation_count:=3;entry_reference:=0;
 annotation_at:=fun i=>nth_error [memory_cfg_test_initial;memory_cfg_test_second;memory_cfg_test_final] i;
 coverage_at:=fun i=>nth_error [[Some 1%nat];[Some 2%nat];[]] i |}.
Example memory_cfg_local_invariants_accept :
 check_invariant (memory_cfg_ops memory_cfg_test_problem) tt memory_cfg_test_evidence=true.
Proof. reflexivity. Qed.
Definition memory_cfg_omitted : invariant_evidence memory_cfg_annotation :=
 {| annotation_count:=3;entry_reference:=0;
 annotation_at:=annotation_at memory_cfg_test_evidence;
 coverage_at:=fun i=>nth_error [[Some 1%nat];[];[]] i |}.
Example memory_cfg_omitted_load_rejected :
 check_invariant (memory_cfg_ops memory_cfg_test_problem) tt memory_cfg_omitted=false.
Proof. reflexivity. Qed.
Definition memory_cfg_wide_initial : memory_cfg_annotation := (memory_cfg_test_value,[full_word_cell]).
Definition memory_cfg_nonleast : invariant_evidence memory_cfg_annotation :=
 {| annotation_count:=3;entry_reference:=0;
 annotation_at:=fun i=>nth_error [memory_cfg_wide_initial;memory_cfg_test_second;memory_cfg_test_final] i;
 coverage_at:=coverage_at memory_cfg_test_evidence |}.
Example memory_cfg_nonleast_accepted :
 check_invariant (memory_cfg_ops memory_cfg_test_problem) tt memory_cfg_nonleast=true.
Proof. reflexivity. Qed.
