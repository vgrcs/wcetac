(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith QArith.
From WcetProof Require Import RegisterIdentity MachineOwnership MachineRoundCore MachineRoundCoreTests
 MachineOccurrenceNames MachineOccurrenceArbitration MachineOccurrenceTransition.
Import ListNotations.
Definition transition_test_core := round_test_core round_test_zero
 (MachineRoundSlots
 (RoundActive (round_test_task RoundEX 17 0 round_test_zero []))
 (RoundActive (round_test_task RoundDI 12 4 round_test_zero []))
 (RoundActive (round_test_task RoundMEM 7 0 round_test_zero [(R0,1%Z)]))) 18 8.
Definition transition_test_names := round_extend_names (occurrence_rank [7;12;17;18]) 18.
Example simultaneous_stages_commute :
 machine_round_prepare_valid round_test_two_model (round_rename_core transition_test_names transition_test_core) =
 round_result_map (round_rename_prepared transition_test_names)
 (machine_round_prepare_valid round_test_two_model transition_test_core).
Proof. vm_compute; reflexivity. Qed.
Example cold_fetch_commutes :
 machine_round_prepare_valid round_test_model (round_rename_core (fun n=>n+10)%nat round_test_cold) =
 round_result_map (round_rename_prepared (fun n=>n+10)%nat)
 (machine_round_prepare_valid round_test_model round_test_cold).
Proof. vm_compute; reflexivity. Qed.
Example warm_fetch_commutes :
 machine_round_prepare_valid round_test_model (round_rename_core (fun n=>n+10)%nat round_test_warm) =
 round_result_map (round_rename_prepared (fun n=>n+10)%nat)
 (machine_round_prepare_valid round_test_model round_test_warm).
Proof. vm_compute; reflexivity. Qed.
Example collapse_fresh_breaks_publication :
 round_test_observe (fun p=>round_core_next_issue (machine_round_prepared_after p))
 (machine_round_prepare_valid round_test_model (round_rename_core (fun _=>0)%nat round_test_cold)) = Some 1%nat /\
 round_test_observe (fun p=>round_core_next_issue (machine_round_prepared_after p))
 (round_result_map (round_rename_prepared (fun _=>0)%nat)
 (machine_round_prepare_valid round_test_model round_test_cold)) = Some 0%nat.
Proof. vm_compute; auto. Qed.
