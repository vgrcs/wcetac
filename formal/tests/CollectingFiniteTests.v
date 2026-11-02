(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List ZArith QArith Lia.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions
  LRService LRSemantics MachineRoundCore CacheLRU CollectingSlots CollectingCacheFinite CollectingFinite.
Import ListNotations.

Definition finite_test_precise := SignedInterval 7 7.
Definition finite_test_wide := SignedInterval 0 10.
Definition finite_test_task bounds phase destination occurrence cache :=
  CollectingFiniteTask (InstructionOccurrence occurrence 0) 4 phase
    (repeat bounds 16) [(destination, bounds)] cache.
Definition finite_test_core bounds pc next_issue next_request task reuse cache :=
  CollectingFiniteCore (repeat bounds 16) pc
    (CollectingFiniteSlots (CollectingFiniteActive task)
      (CollectingFiniteReusable reuse) (CollectingFiniteReusable RoundOldDone))
    next_issue next_request cache.
Definition finite_test_lower_task :=
  finite_test_task finite_test_precise RoundMEM R0 8 [(0%Z, 0%nat)].
Definition finite_test_upper_task :=
  finite_test_task finite_test_wide RoundMEM R0 8 [(0%Z, 2%nat)].
Definition finite_test_lower := finite_test_core finite_test_precise 4 9 3
  finite_test_lower_task RoundReady [(0%Z, 0%nat)].
Definition finite_test_upper := finite_test_core finite_test_wide 4 9 3
  finite_test_upper_task RoundReady [(0%Z, 2%nat)].

Example finite_nonleast_complete_state_inclusion :
  collecting_finite_core_leb finite_test_lower finite_test_upper = true.
Proof. vm_compute; reflexivity. Qed.
Example finite_nonleast_representation_admitted :
  collecting_finite_core_admitb 4 finite_test_upper = true.
Proof. vm_compute; reflexivity. Qed.
Example finite_narrowing_registers_rejected :
  collecting_finite_core_leb finite_test_upper finite_test_lower = false.
Proof. vm_compute; reflexivity. Qed.
Example finite_wrong_phase_rejected :
  collecting_finite_task_leb finite_test_lower_task
    (finite_test_task finite_test_wide RoundEX R0 8 [(0%Z, 2%nat)]) = false.
Proof. vm_compute; reflexivity. Qed.
Example finite_repeated_address_wrong_occurrence_rejected :
  collecting_finite_task_leb finite_test_lower_task
    (finite_test_task finite_test_wide RoundMEM R0 9 [(0%Z, 2%nat)]) = false.
Proof. vm_compute; reflexivity. Qed.
Example finite_changed_pending_write_destination_rejected :
  collecting_finite_task_leb finite_test_lower_task
    (finite_test_task finite_test_wide RoundMEM R1 8 [(0%Z, 2%nat)]) = false.
Proof. vm_compute; reflexivity. Qed.
Example finite_invented_snapshot_residency_rejected :
  collecting_finite_task_leb finite_test_lower_task
    (finite_test_task finite_test_wide RoundMEM R0 8 [(4%Z, 2%nat)]) = false.
Proof. vm_compute; reflexivity. Qed.
Example finite_changed_reusable_priority_rejected :
  collecting_finite_core_leb finite_test_lower
    (finite_test_core finite_test_wide 4 9 3 finite_test_upper_task
      RoundOldDone [(0%Z, 2%nat)]) = false.
Proof. vm_compute; reflexivity. Qed.
Example finite_changed_fetch_pc_rejected :
  collecting_finite_core_leb finite_test_lower
    (finite_test_core finite_test_wide 8 9 3 finite_test_upper_task
      RoundReady [(0%Z, 2%nat)]) = false.
Proof. vm_compute; reflexivity. Qed.
Example finite_changed_issue_counter_rejected :
  collecting_finite_core_leb finite_test_lower
    (finite_test_core finite_test_wide 4 10 3 finite_test_upper_task
      RoundReady [(0%Z, 2%nat)]) = false.
Proof. vm_compute; reflexivity. Qed.
Example finite_changed_request_counter_rejected :
  collecting_finite_core_leb finite_test_lower
    (finite_test_core finite_test_wide 4 9 4 finite_test_upper_task
      RoundReady [(0%Z, 2%nat)]) = false.
Proof. vm_compute; reflexivity. Qed.
Example finite_short_register_encoding_rejected :
  collecting_finite_registers_admitb (repeat finite_test_wide 15) = false.
Proof. vm_compute; reflexivity. Qed.
Example finite_invalid_interval_encoding_rejected :
  collecting_finite_registers_admitb (repeat (SignedInterval 10 0) 16) = false.
Proof. vm_compute; reflexivity. Qed.
Example finite_outside_keys_have_no_value_promise :
  collecting_finite_registers_meaning (repeat finite_test_precise 16) 100%nat =
    collecting_finite_default.
Proof. reflexivity. Qed.

Definition finite_test_actual_task := MachineRoundTask (InstructionOccurrence 8 0)
  4 RoundMEM (fun _ => 7%Z) [(R0, 7%Z)]
  (collecting_finite_cache_gamma [(0%Z, 0%nat)]).
Definition finite_test_actual := MachineRoundCore (fun _ => 7%Z) 4
  (MachineRoundSlots (RoundActive finite_test_actual_task)
    (RoundReusable RoundReady) (RoundReusable RoundOldDone)) 9 3
  (collecting_finite_cache_gamma [(0%Z, 0%nat)]) (lr_service_initial 0).

Lemma finite_test_registers_cover :
  machine_registers_gamma
    (collecting_finite_registers_meaning (repeat finite_test_precise 16)) (fun _ => 7%Z).
Proof.
  assert (Hprecise : interval_gamma finite_test_precise 7).
  { unfold finite_test_precise, interval_gamma; cbn; unfold word_minimum, word_maximum; lia. }
  assert (Htop : interval_gamma collecting_finite_default 7).
  { unfold collecting_finite_default, interval_gamma; cbn; unfold word_minimum, word_maximum; lia. }
  intros key; unfold collecting_finite_registers_meaning.
  generalize 16%nat as count. intros count; revert key.
  induction count; intros [|key]; simpl; auto.
Qed.

Lemma finite_test_lower_covers_actual :
  collecting_core_gamma (collecting_finite_core_meaning finite_test_lower) finite_test_actual.
Proof.
  constructor; cbn; try reflexivity.
  - apply finite_test_registers_cover.
  - constructor; [constructor|constructor|constructor].
    constructor; cbn; try reflexivity.
    + apply finite_test_registers_cover.
    + constructor; [|constructor]. split; [reflexivity|].
      unfold interval_gamma, finite_test_precise; cbn; unfold word_minimum, word_maximum; lia.
    + apply cache_information_refl.
  - apply cache_information_refl.
Qed.

Example finite_nonleast_state_covers_actual_with_live_pipeline :
  collecting_core_gamma (collecting_finite_core_meaning finite_test_upper) finite_test_actual.
Proof.
  eapply collecting_finite_core_leb_contains.
  - exact finite_nonleast_complete_state_inclusion.
  - exact finite_test_lower_covers_actual.
Qed.

Print Assumptions finite_nonleast_state_covers_actual_with_live_pipeline.
