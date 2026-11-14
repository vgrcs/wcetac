(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import Word32 WordMemory WordMemoryValues.
Import ListNotations.
Open Scope Z_scope.
Definition memory_values_demo : abstract_word_memory := fun address=>
 if Nat.eqb address 0 then InitializedWord (SignedInterval 3 3)
 else InitializedWord (SignedInterval 8 8).
Example uncertain_load_hull : load_word_candidates memory_values_demo [0%nat;1%nat]=
 Some (InitializedWord (SignedInterval 3 8)).
Proof. reflexivity. Qed.
Example no_address_not_an_empty_execution : load_word_candidates memory_values_demo []=None.
Proof. reflexivity. Qed.
Example uninitialized_load_live :
 cell_gamma UninitializedWord 17.
Proof. unfold cell_gamma,word_minimum,word_maximum; split; discriminate. Qed.
Example uninitialized_load_full_numeric :
 cell_numeric_includedb UninitializedWord full_word_cell=true /\
 cell_numeric_includedb full_word_cell UninitializedWord=true.
Proof. split; reflexivity. Qed.
Example unknown_not_included_in_known :
 cell_numeric_includedb UninitializedWord (InitializedWord (SignedInterval 3 3))=false.
Proof. reflexivity. Qed.
Example strong_store_load :
 load_word_candidates (strong_word_store memory_values_demo 0 (InitializedWord (SignedInterval 5 5))) [0%nat]=
 Some (InitializedWord (SignedInterval 5 5)).
Proof. reflexivity. Qed.
Example uncertain_store_load :
 load_word_candidates (weak_word_stores memory_values_demo [0%nat;1%nat] (InitializedWord (SignedInterval 5 5))) [0%nat;1%nat]=
 Some (InitializedWord (SignedInterval 3 8)).
Proof. reflexivity. Qed.
Example unknown_cell_remains_possible_after_weak_store :
 weak_word_store (fun _=>UninitializedWord) 0 (InitializedWord (SignedInterval 5 5)) 0=full_word_cell.
Proof. reflexivity. Qed.
