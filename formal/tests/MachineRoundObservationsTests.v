(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Native scheduling guards include arbitrary nonempty admitted entries. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore
  MachineRoundOrdering MachineRoundOwnership MachineRoundObservations PipelineObserved MachineRoundCoreTests MachineRoundOwnershipTests.
Import ListNotations.
Local Open Scope nat_scope.

Example observed_inventory_hazard_frontier :
  machine_observed_decoded_interval round_test_hazard_core 0 1.
Proof.
  split; [lia|]. split; [vm_compute; lia|]. intros serial.
  rewrite <- machine_observed_decoded_liveb_spec.
  cbn [machine_observed_decoded_liveb machine_observed_decoded_task round_test_hazard_core round_test_core machine_round_slot_list round_core_slots round_core_slot0 round_core_slot1 round_core_slot2 existsb machine_round_task_serial round_core_task_occurrence occurrence_number round_test_mem_task round_test_di_task round_test_task round_core_task_phase].
  rewrite andb_false_r,andb_true_r,!orb_false_r,Nat.eqb_eq. intuition lia.
Qed.

Example observed_inventory_capacity_reads_incoming_slots :
  machine_observed_live_count round_test_hazard_core = 2 /\
  machine_round_reuse_index (round_core_slots round_test_hazard_core) = Some 2.
Proof. vm_compute; split; reflexivity. Qed.

Definition observed_inventory_resources serial := if Nat.eqb serial 0 then [0] else [1;0].
Definition observed_inventory_hazard_history := ObservedPrefix 7
  [ObservedIssue 0 false;ObservedIssue 1 false] [5] [].

Example observed_inventory_same_round_retirement_still_blocks_decode :
  observed_retire_enabled observed_inventory_hazard_history = true /\
  observed_decode_enabled observed_inventory_resources observed_inventory_hazard_history = false /\
  machine_round_dependencies_clear round_test_two_model round_test_hazard_core round_test_move = false.
Proof. vm_compute; repeat split; reflexivity. Qed.

Example observed_inventory_retirement_release_is_next_round :
  observed_decode_enabled observed_inventory_resources
    (observed_step observed_inventory_resources None observed_inventory_hazard_history) = true.
Proof. vm_compute; reflexivity. Qed.

Definition observed_inventory_three_di := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive (round_test_task RoundDI 2 0 round_test_zero []))
    (RoundActive (round_test_task RoundDI 0 0 round_test_zero []))
    (RoundActive (round_test_task RoundDI 1 0 round_test_zero []))) 3 4.

Example observed_inventory_nonleast_entry_can_have_three_di :
  machine_round_core_admitted round_test_model observed_inventory_three_di = true /\
  machine_round_orderedb observed_inventory_three_di = true /\
  machine_observed_live_count observed_inventory_three_di = 3 /\
  machine_round_decode_index (round_core_slots observed_inventory_three_di) = Some 1 /\
  machine_round_reuse_index (round_core_slots observed_inventory_three_di) = None.
Proof. vm_compute; repeat split; reflexivity. Qed.

Example observed_inventory_nonleast_entry_decoded_frontier_zero :
  machine_observed_decoded_interval observed_inventory_three_di 0 0.
Proof.
  split; [lia|]. split; [vm_compute; lia|]. intros serial.
  rewrite <- machine_observed_decoded_liveb_spec.
  cbn [machine_observed_decoded_liveb machine_observed_decoded_task observed_inventory_three_di round_test_core machine_round_slot_list round_core_slots round_core_slot0 round_core_slot1 round_core_slot2 existsb machine_round_task_serial round_core_task_occurrence occurrence_number round_test_task round_core_task_phase].
  rewrite !andb_false_r. simpl. lia.
Qed.

Example observed_inventory_initial_issue_guard_has_no_time_cost :
  machine_observed_live_count round_test_cold = 0 /\
  machine_round_reuse_index (round_core_slots round_test_cold) = Some 0.
Proof. vm_compute; split; reflexivity. Qed.
