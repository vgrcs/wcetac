(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Prefix observations use existing guards and emitted occurrence identities;
   no future decode, retirement, or departure is supplied. *)
From Stdlib Require Import List Bool Arith ZArith.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore
  MachineRoundOrdering MachineRoundPrefix MachineRoundCoreTests MachineRoundOrderingTests.
Import ListNotations.

Example prefix_oldest_decode_is_derived_from_serials :
  option_map machine_round_task_serial (machine_round_decoding round_test_two_model round_test_oldest_core) =
    Some 1%nat.
Proof. vm_compute; reflexivity. Qed.

Example prefix_stalled_decode_has_no_observation :
  machine_round_decoding round_test_two_model round_test_hazard_core = None.
Proof. vm_compute; reflexivity. Qed.

Example prefix_decode_is_observed_after_dependency_commit :
  option_map machine_round_task_serial (machine_round_decoding round_test_two_model
    (round_test_advance round_test_two_model round_test_hazard_core)) = Some 1%nat.
Proof. vm_compute; reflexivity. Qed.

Example prefix_cold_fetch_is_not_yet_a_decode :
  machine_round_decoding round_test_model round_test_first_miss = None.
Proof. vm_compute; reflexivity. Qed.

Example prefix_retirement_records_the_old_occurrence :
  round_test_observe machine_round_observed_retires
    (machine_prepare_round round_test_two_model round_test_issue_retire_core) =
      Some [InstructionOccurrence 0 0].
Proof. vm_compute; reflexivity. Qed.

Example prefix_cold_issue_has_no_retirement :
  round_test_observe machine_round_observed_retires
    (machine_prepare_round round_test_model round_test_cold) = Some [].
Proof. vm_compute; reflexivity. Qed.

Example prefix_execute_is_not_premature_retirement :
  round_test_observe machine_round_observed_retires
    (machine_prepare_round round_test_model round_test_execute_core) = Some [].
Proof. vm_compute; reflexivity. Qed.

Definition prefix_permuted_retirement := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive round_test_di_task) (RoundReusable RoundReady)
    (RoundActive round_test_mem_task)) 2 8.
Example prefix_retirement_is_independent_of_slot_position :
  machine_round_orderedb prefix_permuted_retirement = true /\
  round_test_observe machine_round_observed_retires
    (machine_prepare_round round_test_two_model prefix_permuted_retirement) =
      Some [InstructionOccurrence 0 0].
Proof. vm_compute; auto. Qed.

Example prefix_repeated_addresses_keep_distinct_decode_identity :
  option_map machine_round_task_serial (machine_round_decoding round_test_model
    (round_test_advance round_test_model
      (round_test_advance round_test_model ordering_same_address))) = Some 8%nat.
Proof. vm_compute; reflexivity. Qed.

Example prefix_symbolic_selected_decode_survives_publication model core prepared task :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_decoding model core = Some task ->
  exists index,
    nth_error (machine_round_slot_list (round_core_slots core)) index = Some (RoundActive task) /\
    nth_error (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) index =
      Some (RoundActive (machine_round_task_decoded core task)).
Proof. apply machine_round_observed_decode_published. Qed.

Example prefix_symbolic_no_hypothetical_completion model core prepared occurrence :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  In occurrence (machine_round_observed_retires prepared) <->
  exists task, In (RoundActive task) (machine_round_slot_list (round_core_slots core)) /\
    round_core_task_phase task = RoundMEM /\ occurrence = round_core_task_occurrence task.
Proof. apply machine_round_observed_retire_source. Qed.

Print Assumptions prefix_symbolic_selected_decode_survives_publication.
Print Assumptions prefix_symbolic_no_hypothetical_completion.
