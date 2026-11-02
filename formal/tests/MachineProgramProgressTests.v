(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Finite-source progress and explicit drained exits. The rank is a logical
   termination measure and does not assign an execution-time constant. *)
From Stdlib Require Import List Bool Arith ZArith QArith Lia.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineBlocking
  MachineRoundCore MachineRoundProgress MachineProgram MachineProgramProgress
  MachineRoundCoreTests.
Import ListNotations.
Local Open Scope nat_scope.

Definition program_progress_single := MachineProgram 0%Z [round_test_add].
Definition program_progress_two := MachineProgram 0%Z [round_test_add;round_test_move].
Definition program_progress_single_model := machine_program_model program_progress_single round_test_model.
Definition program_progress_two_model := machine_program_model program_progress_two round_test_two_model.

Example program_progress_initial_budget_is_logical :
  machine_program_rank program_progress_single round_test_cold = 5 /\
  machine_round_work round_test_cold = 0.
Proof. vm_compute; auto. Qed.

Example program_progress_final_cold_issue_consumes_budget_before_draining :
  round_test_observe (fun p => (machine_program_rank program_progress_single (machine_round_prepared_after p),
    round_core_next_issue (machine_round_prepared_after p),
    machine_program_terminal program_progress_single (machine_round_prepared_after p)))
    (machine_prepare_round program_progress_single_model round_test_cold) = Some (4,1,false).
Proof. vm_compute; reflexivity. Qed.

Example program_progress_hit_and_miss_have_different_stage_work :
  round_test_observe (fun p => machine_program_rank program_progress_single (machine_round_prepared_after p))
    (machine_prepare_round program_progress_single_model round_test_warm) = Some 3 /\
  round_test_observe (fun p => machine_program_rank program_progress_single (machine_round_prepared_after p))
    (machine_prepare_round program_progress_single_model round_test_cold) = Some 4.
Proof. vm_compute; auto. Qed.

Definition program_progress_ex_hazard := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive (round_test_task RoundEX 0 0%Z round_test_zero []))
    (RoundActive round_test_di_task) (RoundReusable RoundReady)) 2 8%Z.
Example program_progress_stalled_decode_with_ex_still_decreases :
  machine_program_rank program_progress_two program_progress_ex_hazard = 5 /\
  round_test_observe (fun p => (machine_program_rank program_progress_two (machine_round_prepared_after p),
    round_test_phase (round_core_slot1 (round_core_slots (machine_round_prepared_after p)))))
    (machine_prepare_round program_progress_two_model program_progress_ex_hazard) = Some (4,Some RoundDI).
Proof. vm_compute; auto. Qed.

Definition program_progress_last_mem := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive round_test_mem_task) (RoundReusable RoundReady)
    (RoundReusable RoundReady)) 1 4%Z.
Definition program_progress_drained := round_test_advance program_progress_single_model program_progress_last_mem.
Example program_progress_last_retirement_reaches_drained_exit :
  machine_program_rank program_progress_single program_progress_last_mem = 1 /\
  machine_program_rank program_progress_single program_progress_drained = 0 /\
  machine_program_terminal program_progress_single program_progress_drained = true /\
  round_core_slot0 (round_core_slots program_progress_drained) = RoundReusable RoundOldDone.
Proof. vm_compute; auto. Qed.

Example program_progress_retired_done_stops_without_an_extra_round :
  machine_program_transition program_progress_single round_test_model None
    (MachineBoundary program_progress_drained) = RoundCoreSuccess None.
Proof. vm_compute; reflexivity. Qed.

Definition program_progress_bad_cursor := round_test_core round_test_zero
  (MachineRoundSlots (RoundReusable RoundReady) (RoundReusable RoundReady)
    (RoundReusable RoundReady)) 1 8%Z.
Example program_progress_absent_image_entry_is_not_an_exit :
  machine_program_image program_progress_single 8%Z = None /\
  machine_program_terminal program_progress_single program_progress_bad_cursor = false /\
  machine_program_transition program_progress_single round_test_model None
    (MachineBoundary program_progress_bad_cursor) = RoundCoreUnknown RoundInvalidTask.
Proof. vm_compute; auto. Qed.

Definition program_progress_three := MachineProgram 0%Z [round_test_add;round_test_add;round_test_add].
Definition program_progress_nonleast := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive (round_test_task RoundDI 2 0%Z round_test_zero []))
    (RoundActive (round_test_task RoundDI 1 0%Z round_test_zero []))
    (RoundActive (round_test_task RoundDI 0 0%Z round_test_zero []))) 3 12%Z.
Example program_progress_unreachable_repeated_addresses_still_drain :
  machine_round_core_admitted (machine_program_model program_progress_three round_test_model)
    program_progress_nonleast = true /\
  machine_program_cursorb program_progress_three program_progress_nonleast = true /\
  machine_program_rank program_progress_three program_progress_nonleast = 9 /\
  round_test_observe (fun p => machine_program_rank program_progress_three (machine_round_prepared_after p))
    (machine_prepare_round (machine_program_model program_progress_three round_test_model)
      program_progress_nonleast) = Some 8.
Proof. vm_compute; auto. Qed.

Example program_progress_strict_on_arbitrary_admitted_annotations program parameters core prepared :
  machine_program_admitted program = true -> machine_program_cursor program core ->
  machine_prepare_round (machine_program_model program parameters) core = RoundCoreSuccess prepared ->
  machine_program_terminal program core = false ->
  machine_program_rank program (machine_round_prepared_after prepared) < machine_program_rank program core.
Proof. apply machine_program_rank_decreases. Qed.

Definition program_progress_high := MachineProgram 4294967284%Z [round_test_add].
Example program_progress_highest_aligned_supported_exit :
  machine_program_admitted program_progress_high = true /\
  machine_program_exit program_progress_high = 4294967288%Z /\
  occurrence_pc (Some (InstructionOccurrence 1 (machine_program_exit program_progress_high))) =
    PcOperand 4294967292%Z.
Proof. vm_compute; auto. Qed.

Example program_progress_rejects_unsupported_exit_even_with_valid_last_instruction :
  machine_program_admitted (MachineProgram 4294967288%Z [round_test_add]) = false.
Proof. vm_compute; reflexivity. Qed.

Definition program_progress_empty := MachineProgram 0%Z [].
Example program_progress_empty_program_is_initially_terminal :
  machine_program_rank program_progress_empty round_test_cold = 0 /\
  machine_program_transition program_progress_empty round_test_model None
    (MachineBoundary round_test_cold) = RoundCoreSuccess None.
Proof. vm_compute; auto. Qed.

Print Assumptions program_progress_strict_on_arbitrary_admitted_annotations.
