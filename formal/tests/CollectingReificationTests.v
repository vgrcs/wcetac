(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List ZArith Arith QArith Lia.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions
  MachineRoundCore CacheLRU CollectingSlots CollectingCacheFinite CollectingFinite CollectingReification.
Import ListNotations.
Local Open Scope Z_scope.

Definition reify_test_registers : register_file signed_interval :=
  fun key => SignedInterval (Z.of_nat key) (Z.of_nat key + 5).

Example reify_preserves_all_sixteen_numeric_registers :
  forall key, (key < 16)%nat ->
  collecting_finite_registers_meaning (collecting_reify_registers reify_test_registers) key =
    reify_test_registers key.
Proof. apply collecting_reify_registers_key. Qed.

Example reify_retains_pc_operand_register :
  register_read
    (collecting_finite_registers_meaning (collecting_reify_registers reify_test_registers)) PC =
    SignedInterval 15 20.
Proof. vm_compute. reflexivity. Qed.

Example reify_unrepresented_keys_are_word_top :
  collecting_finite_registers_meaning (collecting_reify_registers reify_test_registers) 99%nat =
    SignedInterval word_minimum word_maximum.
Proof. vm_compute. reflexivity. Qed.

(* This functional cache has infinite support. Reification is still sound:
   no finite-image hypothesis has been hidden in its implementation. Actual
   finite hardware-cache admission is a separate semantic restriction. *)
Definition reify_test_infinite_cache : machine_round_cache :=
  fun address => Some (0%nat, address).

Example reify_samples_only_named_cache_addresses :
  collecting_reify_cache [0;4] reify_test_infinite_cache = [(0,0%nat); (4,0%nat)].
Proof. vm_compute. reflexivity. Qed.

Example reify_forgets_unlisted_facts :
  collecting_finite_cache_gamma (collecting_reify_cache [0;4] reify_test_infinite_cache) 8 = None /\
  reify_test_infinite_cache 8 = Some (0%nat,8).
Proof. split; vm_compute; reflexivity. Qed.

Example reify_does_not_assume_finite_original_cache_support :
  cache_contains
    (collecting_finite_cache_gamma (collecting_reify_cache [0;4] reify_test_infinite_cache))
    reify_test_infinite_cache.
Proof. apply collecting_reify_cache_contains, cache_information_refl. Qed.

Definition reify_test_wrong_value : machine_round_cache :=
  fun address => if Z.eq_dec address 4 then Some (1%nat, 99) else Some (0%nat,address).

Example reify_does_not_fabricate_immutable_cache_values :
  collecting_reify_cache [0;4] reify_test_wrong_value = [(0,0%nat)].
Proof. vm_compute. reflexivity. Qed.

Example reify_dropping_wrong_value_remains_conservative :
  cache_contains
    (collecting_finite_cache_gamma (collecting_reify_cache [0;4] reify_test_wrong_value))
    reify_test_wrong_value.
Proof. apply collecting_reify_cache_contains, cache_information_refl. Qed.

Example reify_duplicates_do_not_break_containment :
  cache_contains
    (collecting_finite_cache_gamma (collecting_reify_cache [4;4] reify_test_infinite_cache))
    reify_test_infinite_cache.
Proof. apply collecting_reify_cache_contains, cache_information_refl. Qed.

Example reify_duplicate_admission_is_separate :
  collecting_finite_cache_admitb 2 (collecting_reify_cache [4;4] reify_test_infinite_cache) = false.
Proof. vm_compute. reflexivity. Qed.

Definition reify_test_operands : register_file signed_interval := fun _ => SignedInterval 0 10.
Definition reify_test_actual_operands : register_file Z := fun _ => 4.
Definition reify_test_current : register_file signed_interval := fun _ => collecting_finite_default.
Definition reify_test_actual_current : register_file Z := fun _ => 100.
Definition reify_test_occurrence := InstructionOccurrence 42 0.
Definition reify_test_task := CollectingTask reify_test_occurrence 4 RoundEX
  reify_test_operands [] cache_empty.
Definition reify_test_concrete_task := MachineRoundTask reify_test_occurrence 4 RoundEX
  reify_test_actual_operands [] cache_empty.
Definition reify_test_core := CollectingCore reify_test_current 4
  (CollectingSlots (CollectingActive reify_test_task)
    (CollectingReusable RoundReady) (CollectingReusable RoundOldDone)) 43 9 cache_empty.
Definition reify_test_model := MachineRoundModel (fun _ => None) 2 0%Q 1%Q 1%Q.
Definition reify_test_concrete_core := MachineRoundCore reify_test_actual_current 4
  (MachineRoundSlots (RoundActive reify_test_concrete_task)
    (RoundReusable RoundReady) (RoundReusable RoundOldDone)) 43 9 cache_empty
  (round_core_service (machine_round_initial reify_test_model reify_test_actual_current 0)).

Lemma reify_test_task_containment : collecting_task_gamma reify_test_task reify_test_concrete_task.
Proof.
  constructor; try reflexivity.
  - intro key. change (interval_gamma (SignedInterval 0 10) 4).
    unfold interval_gamma, word_minimum, word_maximum; simpl; lia.
  - constructor.
  - apply cache_empty_contains.
Qed.

Lemma reify_test_core_containment : collecting_core_gamma reify_test_core reify_test_concrete_core.
Proof.
  constructor; try reflexivity.
  - intro key. change (interval_gamma (SignedInterval word_minimum word_maximum) 100).
    unfold interval_gamma, word_minimum, word_maximum; simpl; lia.
  - constructor; constructor; apply reify_test_task_containment.
  - apply cache_empty_contains.
Qed.

Example reify_nonempty_unreachable_nonleast_annotation_is_covered :
  collecting_core_gamma (collecting_finite_core_meaning (collecting_reify [] reify_test_core))
    reify_test_concrete_core.
Proof. apply collecting_reify_contains, reify_test_core_containment. Qed.

Example reify_keeps_phase_occurrence_and_captured_operands :
  match collecting_finite_slot0 (collecting_finite_core_slots (collecting_reify [] reify_test_core)) with
  | CollectingFiniteReusable _ => False
  | CollectingFiniteActive task =>
      collecting_finite_task_phase task = RoundEX /\
      collecting_finite_task_occurrence task = reify_test_occurrence /\
      nth 0 (collecting_finite_task_operands task) collecting_finite_default = SignedInterval 0 10
  end.
Proof. repeat split; reflexivity. Qed.

Print Assumptions reify_does_not_assume_finite_original_cache_support.
Print Assumptions reify_nonempty_unreachable_nonleast_annotation_is_covered.
