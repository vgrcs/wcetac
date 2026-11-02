(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Source alignment is specific to the dense ordinary program profile. A
   general control-flow occurrence may revisit an address; this profile has
   no backedge and cannot use that fact to excuse a wrong source index. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore
  MachineRoundOrdering MachineRoundOwnership MachineProgram MachineProgramOccurrences MachineRoundCoreTests.
Import ListNotations.
Local Open Scope nat_scope.

Definition occurrence_test_program := MachineProgram 0 [round_test_add;round_test_move].
Definition occurrence_test_model := machine_program_model occurrence_test_program round_test_model.
Definition occurrence_wrong_mem := round_test_task RoundMEM 0 4 round_test_zero [(R1,0%Z)].
Definition occurrence_swapped_core := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive occurrence_wrong_mem)
    (RoundActive (round_test_task RoundDI 1 0 round_test_zero [])) (RoundReusable RoundReady)) 2 8.

Example occurrence_initial_alignment :
  machine_program_occurrences_alignedb occurrence_test_program round_test_cold = true.
Proof. reflexivity. Qed.

Example occurrence_matching_fetch_cursor_does_not_establish_live_source_identity :
  machine_program_cursorb occurrence_test_program occurrence_swapped_core = true /\
  machine_round_core_admitted occurrence_test_model occurrence_swapped_core = true /\
  machine_round_orderedb occurrence_swapped_core = true /\
  machine_program_occurrences_alignedb occurrence_test_program occurrence_swapped_core = false.
Proof. vm_compute; auto. Qed.

Example occurrence_swapped_sources_still_have_contiguous_serials :
  machine_round_live_interval occurrence_swapped_core 0.
Proof.
  split; [vm_compute; lia|]. intros serial; rewrite machine_round_live_iff_ids; vm_compute; intuition lia.
Qed.

Definition occurrence_duplicate_address := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive (round_test_task RoundDI 0 0 round_test_zero []))
    (RoundActive (round_test_task RoundDI 1 0 round_test_zero [])) (RoundReusable RoundReady)) 2 8.
Example occurrence_repeated_address_is_not_the_next_dense_source_instruction :
  machine_round_core_admitted occurrence_test_model occurrence_duplicate_address = true /\
  machine_program_occurrences_alignedb occurrence_test_program occurrence_duplicate_address = false.
Proof. vm_compute; auto. Qed.

Example occurrence_fresh_issue_matches_source_position :
  round_test_observe (fun p => machine_program_occurrences_alignedb occurrence_test_program
    (machine_round_prepared_after p)) (machine_prepare_round occurrence_test_model round_test_cold) = Some true.
Proof. vm_compute; reflexivity. Qed.

Example occurrence_old_and_fresh_survive_with_their_own_source_addresses :
  round_test_observe (fun p => machine_program_occurrences_alignedb occurrence_test_program
    (machine_round_prepared_after p)) (machine_prepare_round occurrence_test_model round_test_first_miss) = Some true.
Proof. vm_compute; reflexivity. Qed.

Example occurrence_simultaneous_retirement_and_issue_preserve_source_alignment :
  round_test_observe (fun p => machine_program_occurrences_alignedb occurrence_test_program
    (machine_round_prepared_after p))
    (machine_prepare_round occurrence_test_model round_test_issue_retire_core) = Some true.
Proof. vm_compute; reflexivity. Qed.

Example occurrence_symbolic_preservation_has_no_reachability_premise program model core prepared :
  machine_program_cursor program core -> machine_program_occurrences_aligned program core ->
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_program_occurrences_aligned program (machine_round_prepared_after prepared).
Proof. apply machine_prepare_round_preserves_occurrences_aligned. Qed.

Print Assumptions occurrence_symbolic_preservation_has_no_reachability_premise.
