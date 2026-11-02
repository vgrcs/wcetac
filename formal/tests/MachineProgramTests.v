(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Explicit dense-program exits and independent image admission. A missing
   transition while polling is not a witness of source completion. *)
From Stdlib Require Import List Bool ZArith QArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineRetirement
  LRSemantics MachineRoundCore MachineBlocking MachineProgram.
Import ListNotations.
Local Open Scope Z_scope.

Definition mpt_file : register_file Z := fun _ => 0.
Definition mpt_move := MachineMove R0 (MachineConstant 7).
Definition mpt_empty := MachineProgram 0 [].
Definition mpt_program := MachineProgram 0 [mpt_move].
Definition mpt_parameters := MachineRoundModel (fun _ => None) 4 1%Q 1%Q 1%Q.
Definition mpt_model := machine_program_model mpt_program mpt_parameters.
Definition mpt_initial := machine_round_initial mpt_model mpt_file 0.
Definition mpt_empty_initial := machine_round_initial
  (machine_program_model mpt_empty mpt_parameters) mpt_file 0.
Definition mpt_mem := MachineRoundTask (InstructionOccurrence 0 0) 4 RoundMEM
  mpt_file [(R0,7)] (fun _ => None).
Definition mpt_at_exit := MachineRoundCore mpt_file 4
  (MachineRoundSlots (RoundActive mpt_mem)
    (RoundReusable RoundReady) (RoundReusable RoundReady))
  1 0 (fun _ => None) (lr_service_initial 1).
Definition mpt_retired := match machine_program_transition mpt_program mpt_parameters
    None (MachineBoundary mpt_at_exit) with
  | RoundCoreSuccess (Some (MachineBoundary after)) => after
  | _ => mpt_at_exit end.

Example mpt_empty_program_stops_at_zero_ticks :
  machine_program_admitted mpt_empty = true /\
  machine_program_transition mpt_empty mpt_parameters None (MachineBoundary mpt_empty_initial) =
    RoundCoreSuccess None /\
  lr_service_clock (round_core_service mpt_empty_initial) = 0%Q.
Proof. vm_compute; repeat split; reflexivity. Qed.

Example mpt_parameter_image_does_not_override_program :
  round_core_model_image mpt_parameters 0 = None /\
  round_core_model_image mpt_model 0 = Some (RetirementNumeric mpt_move) /\
  round_core_model_image (machine_program_model mpt_program
    (MachineRoundModel (fun _ => Some (RetirementBranch 12)) 4 1%Q 1%Q 1%Q)) 0 =
      Some (RetirementNumeric mpt_move).
Proof. repeat split; reflexivity. Qed.

Example mpt_unsupported_numeric_instruction_denied :
  machine_program_admitted
    (MachineProgram 0 [MachineMove R0 (MachineRegister CPSR)]) = false.
Proof. reflexivity. Qed.

Example mpt_pc_destination_denied :
  machine_program_admitted (MachineProgram 0 [MachineMove PC (MachineConstant 4)]) = false /\
  machine_program_admitted (MachineProgram 0 [MachineMove R15 (MachineConstant 4)]) = false.
Proof. split; reflexivity. Qed.

Example mpt_misaligned_and_negative_entries_denied :
  machine_program_admitted (MachineProgram 2 [mpt_move]) = false /\
  machine_program_admitted (MachineProgram (-4) [mpt_move]) = false.
Proof. vm_compute; split; reflexivity. Qed.

Example mpt_final_instruction_with_unsupported_exit_denied :
  occurrence_pc (Some (InstructionOccurrence 0 4294967288)) = PcOperand 4294967292 /\
  machine_program_admitted (MachineProgram 4294967288 [mpt_move]) = false /\
  machine_program_admitted (MachineProgram 4294967292 []) = false.
Proof. vm_compute; repeat split; reflexivity. Qed.

Example mpt_highest_supported_empty_entry_accepted :
  machine_program_admitted (MachineProgram 4294967288 []) = true.
Proof. reflexivity. Qed.

Example mpt_exit_cursor_with_active_task_does_not_stop :
  machine_round_core_admitted mpt_model mpt_at_exit = true /\
  machine_program_cursorb mpt_program mpt_at_exit = true /\
  machine_program_terminal mpt_program mpt_at_exit = false /\
  machine_program_transition mpt_program mpt_parameters None (MachineBoundary mpt_at_exit) =
    RoundCoreSuccess (Some (MachineBoundary mpt_retired)).
Proof. vm_compute; repeat split; reflexivity. Qed.

Example mpt_drained_exit_preserves_last_commit_and_stops :
  register_read (round_core_registers mpt_retired) R0 = 7 /\
  lr_service_clock (round_core_service mpt_retired) = 1%Q /\
  machine_program_terminal mpt_program mpt_retired = true /\
  machine_program_transition mpt_program mpt_parameters None (MachineBoundary mpt_retired) =
    RoundCoreSuccess None.
Proof. vm_compute; repeat split; reflexivity. Qed.

Example mpt_structurally_terminal_invalid_file_is_not_accepted :
  let invalid := machine_round_initial (machine_program_model mpt_empty mpt_parameters)
    (fun _ => 2147483648) 0 in
  machine_program_terminal mpt_empty invalid = true /\
  machine_program_transition mpt_empty mpt_parameters None (MachineBoundary invalid) =
    RoundCoreUnknown RoundInvalidTask.
Proof. vm_compute; split; reflexivity. Qed.

Example mpt_terminal_invalid_service_model_is_not_accepted :
  machine_program_transition mpt_empty
    (MachineRoundModel (fun _ => None) 4 1%Q 0%Q 1%Q) None (MachineBoundary mpt_empty_initial) =
    RoundCoreUnknown RoundInvalidModel.
Proof. vm_compute; reflexivity. Qed.

Example mpt_await_poll_is_absence_of_step_not_completion :
  machine_program_terminal mpt_program mpt_at_exit = false /\
  machine_program_transition mpt_program mpt_parameters None (MachineAwait mpt_at_exit) =
    RoundCoreSuccess None.
Proof. vm_compute; split; reflexivity. Qed.

Example mpt_missing_image_at_forged_exit_is_not_source_exit :
  let forged := MachineRoundCore mpt_file 8
    (MachineRoundSlots (RoundReusable RoundReady) (RoundReusable RoundReady)
      (RoundReusable RoundReady)) 1 0 (fun _ => None) (lr_service_initial 1) in
  round_core_model_image mpt_model 8 = None /\
  machine_program_transition mpt_program mpt_parameters None (MachineBoundary forged) =
    RoundCoreUnknown RoundInvalidTask.
Proof. vm_compute; split; reflexivity. Qed.

Example mpt_before_exit_agrees_with_ordinary_transition :
  machine_program_transition mpt_program mpt_parameters None (MachineBoundary mpt_initial) =
    machine_transition mpt_model None (MachineBoundary mpt_initial) /\
  machine_program_transition mpt_program mpt_parameters None (MachineBoundary mpt_initial) =
    RoundCoreSuccess (Some (MachineAwait mpt_initial)).
Proof. vm_compute; split; reflexivity. Qed.

Print Assumptions mpt_exit_cursor_with_active_task_does_not_stop.
Print Assumptions mpt_drained_exit_preserves_last_commit_and_stops.
Print Assumptions mpt_await_poll_is_absence_of_step_not_completion.
