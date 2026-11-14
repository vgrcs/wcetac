(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List.
From WcetProof Require Import MachineRoundCore MachineRoundCoreTests
 MachineOccurrenceNames MachineOccurrenceArbitration MachineOccurrenceTransition
 MachineOccurrenceTransitionTests MachineOccurrenceAdmission.
Import ListNotations.
Example admitted_before_normalization :
 machine_round_core_admitted round_test_two_model transition_test_core = true.
Proof. vm_compute; reflexivity. Qed.
Example admitted_after_normalization :
 machine_round_core_admitted round_test_two_model
 (round_rename_core transition_test_names transition_test_core) = true.
Proof. vm_compute; reflexivity. Qed.
Example canonical_admission :
 machine_round_core_admitted round_test_two_model
 (round_rename_core (round_canonical_names transition_test_core) transition_test_core) = true.
Proof. apply round_canonical_admitted; exact admitted_before_normalization. Qed.
Example collapsed_names_rejected :
 machine_round_core_admitted round_test_two_model
 (round_rename_core (fun _=>0) transition_test_core) = false.
Proof. vm_compute; reflexivity. Qed.
Example checked_preparation_commutes :
 machine_prepare_round round_test_two_model (round_rename_core transition_test_names transition_test_core) =
 round_result_map (round_rename_prepared transition_test_names)
 (machine_prepare_round round_test_two_model transition_test_core).
Proof. vm_compute; reflexivity. Qed.
