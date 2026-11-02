(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Resource consistency cannot be inferred from phase order or live IDs. *)
From Stdlib Require Import List Bool Arith ZArith QArith Lia.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore
  MachineRoundOrdering MachineRoundOwnership MachineRoundReservations MachineRoundCoreTests.
Import ListNotations.
Local Open Scope nat_scope.

Definition reservations_ex_task := round_test_task RoundEX 1 4 round_test_zero [].
Definition reservations_conflict_core := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive round_test_mem_task) (RoundActive reservations_ex_task)
    (RoundReusable RoundReady)) 2 8.

Example reservations_old_representation_does_not_preclude_conflicts :
  machine_round_core_admitted round_test_two_model reservations_conflict_core = true /\
  machine_round_orderedb reservations_conflict_core = true /\
  machine_round_live_interval reservations_conflict_core 0.
Proof.
  split; [vm_compute; reflexivity|]. split; [vm_compute; reflexivity|].
  split; [vm_compute; lia|]. intros serial; rewrite machine_round_live_iff_ids. vm_compute; intuition lia.
Qed.

Example reservations_shared_source_is_a_real_extra_obligation :
  ~ machine_round_reservations_separated round_test_two_model reservations_conflict_core.
Proof.
  intros H. specialize (H reservations_ex_task round_test_mem_task round_test_move round_test_add).
  assert (Hinex : In (RoundActive reservations_ex_task)
    (machine_round_slot_list (round_core_slots reservations_conflict_core))) by (simpl; auto).
  assert (Hinmem : In (RoundActive round_test_mem_task)
    (machine_round_slot_list (round_core_slots reservations_conflict_core))) by (simpl; auto).
  specialize (H Hinex Hinmem eq_refl eq_refl eq_refl eq_refl 0).
  vm_compute in H. tauto.
Qed.

Example reservations_initial_empty_has_no_conflict :
  machine_round_reservations_separated round_test_two_model round_test_cold.
Proof. intros executing pending execution memory Hin; simpl in Hin; intuition discriminate. Qed.

Example reservations_actual_decode_guard_stalls_conflicting_young_work :
  round_test_observe (fun p => round_test_phase (round_core_slot1
    (round_core_slots (machine_round_prepared_after p))))
    (machine_prepare_round round_test_two_model round_test_hazard_core) = Some (Some RoundDI).
Proof. vm_compute; reflexivity. Qed.

Definition reservations_independent_image address :=
  if Z.eqb address 0 then Some (MachineRetirement.RetirementNumeric round_test_add)
  else if Z.eqb address 4 then Some (MachineRetirement.RetirementNumeric (MachineMove R2 (MachineConstant 9)))
  else None.
Definition reservations_independent_model := MachineRoundModel reservations_independent_image 2 2%Q 1%Q 1%Q.
Definition reservations_parallel_core := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive (round_test_task RoundEX 0 0 round_test_zero []))
    (RoundActive (round_test_task RoundDI 1 4 round_test_zero [])) (RoundReusable RoundReady)) 2 8.

Example reservations_independent_decode_can_overlap_execute :
  round_test_observe (fun p => (round_test_phase (round_core_slot0
      (round_core_slots (machine_round_prepared_after p))),
    round_test_phase (round_core_slot1 (round_core_slots (machine_round_prepared_after p)))))
    (machine_prepare_round reservations_independent_model reservations_parallel_core) =
      Some (Some RoundMEM,Some RoundEX).
Proof. vm_compute; reflexivity. Qed.

Example reservations_successor_guarantee_has_no_incoming_schedule_premise model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_reservations_separated model (machine_round_prepared_after prepared).
Proof. apply machine_prepare_round_reservations_separated. Qed.

Print Assumptions reservations_shared_source_is_a_real_extra_obligation.
Print Assumptions reservations_successor_guarantee_has_no_incoming_schedule_premise.
