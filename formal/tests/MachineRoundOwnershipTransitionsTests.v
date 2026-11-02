(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import MachineRoundCore MachineBlocking MachineBlockingPreservation
  MachineRoundOrdering MachineRoundOwnership MachineRoundOwnershipTransitions MachineBlockingTests.
Import ListNotations.

Example ownership_await_retains_unissued_interval :
  machine_begin_round mb_model mb_initial = RoundCoreSuccess (MachineAwait mb_initial) /\
  machine_round_live_interval mb_initial 0 /\ round_core_next_issue mb_initial = 0.
Proof. split; [vm_compute; reflexivity|]. split; [apply machine_round_initial_live_interval|reflexivity]. Qed.

Example ownership_resume_publishes_one_new_live_occurrence :
  machine_round_live_interval mb_resumed 0 /\ round_core_next_issue mb_resumed = 1.
Proof.
  split; [|vm_compute; reflexivity]. split; [vm_compute; lia|].
  intros serial. rewrite machine_round_live_iff_ids. vm_compute; intuition lia.
Qed.

Example ownership_response_duration_does_not_change_interval :
  machine_round_live_interval mb_fast_resumed 0 /\ machine_round_live_interval mb_resumed 0.
Proof.
  split; split; try (vm_compute; lia); intros serial; rewrite machine_round_live_iff_ids;
    vm_compute; intuition lia.
Qed.

Example ownership_pending_poll_is_no_transition :
  machine_transition mb_model None (MachineAwait mb_initial) = RoundCoreSuccess None.
Proof. reflexivity. Qed.

Example ownership_actual_resume_transition_preserves_the_witness :
  machine_transition mb_model (Some mb_departure) (MachineAwait mb_initial) =
    RoundCoreSuccess (Some (MachineBoundary mb_resumed)) /\ machine_round_owned mb_resumed.
Proof.
  split; [vm_compute; reflexivity|]. eapply machine_resume_preserves_owned with (core:=mb_initial).
  - apply machine_round_initial_ordered.
  - apply machine_round_initial_owned.
  - exact mb_late_departure_can_resume_operationally.
Qed.

Example ownership_public_transition_admits_arbitrary_ordered_owned_entries model input before after :
  machine_round_ordered (machine_blocking_core before) ->
  machine_round_owned (machine_blocking_core before) ->
  machine_transition model input before = RoundCoreSuccess (Some after) ->
  machine_round_owned (machine_blocking_core after).
Proof. apply machine_transition_preserves_owned. Qed.

Print Assumptions ownership_actual_resume_transition_preserves_the_witness.
Print Assumptions ownership_public_transition_admits_arbitrary_ordered_owned_entries.
