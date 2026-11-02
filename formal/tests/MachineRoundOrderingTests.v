(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Ordering witnesses are independent of service time and cache history.
   They exercise stronger annotation admission, not producer reachability. *)
From Stdlib Require Import List Bool Arith ZArith.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore
  MachineRoundOrdering MachineRoundCoreTests MachineRoundProgressTests.
Import ListNotations.

Example ordering_initial_empty : machine_round_orderedb round_test_cold = true.
Proof. reflexivity. Qed.

Example ordering_slot_permutation_is_irrelevant :
  machine_round_orderedb round_test_oldest_core = true /\
  round_test_observe (fun p => machine_round_orderedb (machine_round_prepared_after p))
    (machine_prepare_round round_test_two_model round_test_oldest_core) = Some true.
Proof. vm_compute; auto. Qed.

Example ordering_three_decode_waiters_advance_the_oldest :
  machine_round_orderedb progress_three_di = true /\
  round_test_observe (fun p => machine_round_orderedb (machine_round_prepared_after p))
    (machine_prepare_round round_test_model progress_three_di) = Some true.
Proof. vm_compute; auto. Qed.

Example ordering_dependency_stall_and_retirement :
  machine_round_orderedb round_test_hazard_core = true /\
  round_test_observe (fun p => machine_round_orderedb (machine_round_prepared_after p))
    (machine_prepare_round round_test_two_model round_test_hazard_core) = Some true.
Proof. vm_compute; auto. Qed.

Example ordering_cold_issue_behind_old_miss :
  round_test_observe (fun p => machine_round_orderedb (machine_round_prepared_after p))
    (machine_prepare_round round_test_two_model round_test_first_miss) = Some true.
Proof. vm_compute; reflexivity. Qed.

Definition ordering_same_address := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive (round_test_task RoundDI 8 0 round_test_zero []))
    (RoundActive (round_test_task RoundEX 3 0 round_test_zero []))
    (RoundReusable RoundReady)) 10 4.
Example ordering_distinct_occurrences_at_same_address :
  machine_round_core_admitted round_test_model ordering_same_address = true /\
  machine_round_orderedb ordering_same_address = true /\
  round_test_observe (fun p => machine_round_orderedb (machine_round_prepared_after p))
    (machine_prepare_round round_test_model ordering_same_address) = Some true.
Proof. vm_compute; auto. Qed.

Definition ordering_inverted := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive (round_test_task RoundDI 0 0 round_test_zero []))
    (RoundActive (round_test_task RoundEX 1 0 round_test_zero []))
    (RoundReusable RoundReady)) 2 4.
Example ordering_old_admission_does_not_establish_age_order :
  machine_round_core_admitted round_test_model ordering_inverted = true /\
  machine_round_orderedb ordering_inverted = false.
Proof. vm_compute; auto. Qed.

Definition ordering_old_fi_younger_di := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive (round_test_task RoundMissFI 0 0 round_test_zero []))
    (RoundActive (round_test_task RoundDI 1 0 round_test_zero []))
    (RoundReusable RoundReady)) 2 4.
Example ordering_unready_old_fetch_cannot_be_omitted :
  machine_round_core_admitted round_test_model ordering_old_fi_younger_di = true /\
  machine_round_orderedb ordering_old_fi_younger_di = false.
Proof. vm_compute; auto. Qed.

Example ordering_retire_and_issue_published_together :
  machine_round_orderedb round_test_issue_retire_core = true /\
  round_test_observe (fun p => machine_round_orderedb (machine_round_prepared_after p))
    (machine_prepare_round round_test_two_model round_test_issue_retire_core) = Some true.
Proof. vm_compute; auto. Qed.

Example ordering_nonleast_annotations_are_not_required_to_be_reachable :
  machine_round_ordered ordering_same_address.
Proof. apply machine_round_orderedb_spec. vm_compute; reflexivity. Qed.

Example ordering_service_translation_has_no_effect core service :
  machine_round_orderedb (machine_round_set_service core service) = machine_round_orderedb core.
Proof. reflexivity. Qed.

Example ordering_symbolic_round_preservation model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_orderedb core = true ->
  machine_round_orderedb (machine_round_prepared_after prepared) = true.
Proof. apply machine_prepare_round_preserves_orderedb. Qed.

Print Assumptions ordering_symbolic_round_preservation.
