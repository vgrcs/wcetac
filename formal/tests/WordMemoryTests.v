(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import Word32 WordMemory.
Import ListNotations.
Open Scope Z_scope.

Definition old_memory : abstract_word_memory :=
  fun _ => InitializedWord (SignedInterval 3 3).
Definition new_word := InitializedWord (SignedInterval 9 9).

Example definite_store_replaces :
  match store_word_candidates old_memory [2%nat] new_word with
  | Some memory => memory 2%nat = new_word
  | None => False
  end.
Proof. reflexivity. Qed.
Example uncertain_store_preserves_old_and_new :
  match store_word_candidates old_memory [2%nat; 5%nat] new_word with
  | Some memory => memory 2%nat = InitializedWord (SignedInterval 3 9) /\
                   memory 5%nat = InitializedWord (SignedInterval 3 9) /\
                   memory 6%nat = old_memory 6%nat
  | None => False
  end.
Proof. vm_compute; repeat split; reflexivity. Qed.
Example uncertain_store_does_not_invent_initialization :
  weak_word_store (fun _ => UninitializedWord) 2%nat new_word 2%nat = full_word_cell.
Proof. reflexivity. Qed.
Example empty_candidates_are_unknown : store_word_candidates old_memory [] new_word = None.
Proof. reflexivity. Qed.
Example aligned_word_address : checked_word_index 0 1024 4096 = Some 1024%nat.
Proof. vm_compute; reflexivity. Qed.
Example unaligned_word_address : checked_word_index 0 1024 4097 = None.
Proof. vm_compute; reflexivity. Qed.
Example out_of_bounds_word_address : checked_word_index 0 1024 4100 = None.
Proof. vm_compute; reflexivity. Qed.
Example negative_word_address : checked_word_index 0 1024 (-4) = None.
Proof. vm_compute; reflexivity. Qed.
