(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Prefix ownership has a proof-only lower endpoint, not a stored schedule. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore
  MachineRoundOrdering MachineRoundPrefix MachineRoundOwnership
  MachineRoundCoreTests MachineRoundOrderingTests.
Import ListNotations.
Local Open Scope nat_scope.

Example ownership_initial_empty : machine_round_live_interval round_test_cold 0.
Proof. apply machine_round_initial_live_interval. Qed.

Example ownership_hazard_prefix_is_contiguous : machine_round_live_interval round_test_hazard_core 0.
Proof.
  split; [vm_compute; lia|]. intros serial. rewrite machine_round_live_iff_ids. vm_compute; intuition lia.
Qed.

Example ownership_oldest_slot_permutation_has_an_explicit_retired_prefix :
  machine_round_live_interval round_test_oldest_core 1.
Proof.
  split; [vm_compute; lia|]. intros serial. rewrite machine_round_live_iff_ids. vm_compute; intuition lia.
Qed.

Example ownership_gaps_are_not_accepted_as_a_prefix retired :
  ~ machine_round_live_interval ordering_same_address retired.
Proof.
  intros [_ Hinterval].
  assert (Hthree : machine_round_live ordering_same_address 3).
  { apply machine_round_live_iff_ids. vm_compute; auto. }
  apply Hinterval in Hthree as [Hlower Hupper].
  assert (Hfive : machine_round_live ordering_same_address 5).
  { apply Hinterval. cbn in *. lia. }
  apply machine_round_live_iff_ids in Hfive. vm_compute in Hfive; intuition discriminate.
Qed.

Definition ownership_nonleast := round_test_core round_test_updated_file
  (MachineRoundSlots (RoundActive (round_test_task RoundDI 9 0 round_test_zero []))
    (RoundActive (round_test_task RoundEX 8 0 round_test_zero []))
    (RoundReusable RoundOldDone)) 10 4.
Example ownership_nonleast_repeated_address_annotation :
  machine_round_core_admitted round_test_model ownership_nonleast = true /\
  machine_round_orderedb ownership_nonleast = true /\
  machine_round_live_interval ownership_nonleast 8.
Proof.
  split; [vm_compute; reflexivity|]. split; [vm_compute; reflexivity|].
  split; [vm_compute; lia|]. intros serial. rewrite machine_round_live_iff_ids. vm_compute; intuition lia.
Qed.

Example ownership_retirement_advances_the_lower_endpoint :
  machine_round_live_interval (round_test_advance round_test_two_model round_test_hazard_core) 1.
Proof.
  split; [vm_compute; lia|]. intros serial. rewrite machine_round_live_iff_ids. vm_compute; intuition lia.
Qed.

Example ownership_final_retirement_leaves_an_empty_interval :
  machine_round_live_interval (round_test_advance round_test_model round_test_mem) 1.
Proof.
  split; [vm_compute; lia|]. intros serial. rewrite machine_round_live_iff_ids. vm_compute; intuition lia.
Qed.

Example ownership_fresh_issue_extends_the_upper_endpoint :
  machine_round_live_interval (round_test_advance round_test_model round_test_reuse_core) 9.
Proof.
  split; [vm_compute; lia|]. intros serial. rewrite machine_round_live_iff_ids. vm_compute; intuition lia.
Qed.

Example ownership_simultaneous_issue_retire_moves_both_endpoints :
  machine_round_live_interval (round_test_advance round_test_two_model round_test_issue_retire_core) 1.
Proof.
  split; [vm_compute; lia|]. intros serial. rewrite machine_round_live_iff_ids. vm_compute; intuition lia.
Qed.

Example ownership_no_event_is_inferred_for_a_future_round model core prepared retired :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_ordered core -> machine_round_live_interval core retired ->
  machine_round_live_interval (machine_round_prepared_after prepared)
    (retired + length (machine_round_observed_retires prepared)).
Proof. apply machine_prepare_round_preserves_live_interval. Qed.

Print Assumptions ownership_no_event_is_inferred_for_a_future_round.
