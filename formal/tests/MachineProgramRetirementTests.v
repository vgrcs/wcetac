(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Bool Arith ZArith.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore
  MachineRoundOrdering MachineRoundOwnership MachineRoundPrefix MachineProgram MachineProgramOccurrences
  MachineOperandInvariant MachineProgramRetirement MachineRoundCoreTests MachineProgramOccurrencesTests.
Import ListNotations.
Local Open Scope nat_scope.

Example source_retirement_commits_current_instruction_and_sequential_pc :
  round_test_observe (fun p =>
    (register_read (round_core_registers (machine_round_prepared_after p)) R0,
     register_read (round_core_registers (machine_round_prepared_after p)) R15,
     machine_round_observed_retires p))
    (machine_prepare_round occurrence_test_model round_test_issue_retire_core) =
      Some (1%Z,4%Z,[InstructionOccurrence 0 0]).
Proof. vm_compute; reflexivity. Qed.

Example source_misalignment_can_execute_the_wrong_source_instruction :
  round_test_observe (fun p =>
    (register_read (round_core_registers (machine_round_prepared_after p)) R0,
     register_read (round_core_registers (machine_round_prepared_after p)) R15,
     machine_round_observed_retires p))
    (machine_prepare_round occurrence_test_model occurrence_swapped_core) =
      Some (0%Z,8%Z,[InstructionOccurrence 0 4]).
Proof. vm_compute; reflexivity. Qed.

Definition source_alias_program := MachineProgram 0
  [MachineBinary MachineAdd SL R0 (MachineConstant 1)].
Example source_aliased_destination_commits_canonically :
  round_test_observe (fun p => register_read (round_core_registers (machine_round_prepared_after p)) R10)
    (machine_prepare_round (machine_program_model source_alias_program round_test_model) round_test_alias_mem) = Some 1%Z.
Proof. vm_compute; reflexivity. Qed.

Definition source_pc_program := MachineProgram 0 [MachineMove R0 (MachineRegister PC)].
Definition source_pc_mem := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive (round_test_task RoundMEM 0 0 round_test_zero [(R0,4%Z)]))
    (RoundReusable RoundReady) (RoundReusable RoundReady)) 1 4.
Example source_pc_operand_uses_its_own_occurrence :
  register_read (round_core_registers source_pc_mem) R15 = 0%Z /\
  round_test_observe (fun p => register_read (round_core_registers (machine_round_prepared_after p)) R0)
    (machine_prepare_round (machine_program_model source_pc_program round_test_model) source_pc_mem) = Some 4%Z.
Proof. vm_compute; auto. Qed.

Example source_retirement_symbolic_current_file_correspondence
    program parameters core prepared retired occurrence :
  machine_prepare_round (machine_program_model program parameters) core = RoundCoreSuccess prepared ->
  machine_round_ordered core -> machine_round_live_interval core retired ->
  machine_program_occurrences_aligned program core ->
  machine_round_operands_current (machine_program_model program parameters) core ->
  In occurrence (machine_round_observed_retires prepared) ->
  exists instruction results,
    occurrence = InstructionOccurrence retired (machine_program_address program retired) /\
    nth_error (machine_program_code program) retired = Some instruction /\
    machine_eval_concrete (Some occurrence) (round_core_registers core) instruction = Some results /\
    round_core_registers (machine_round_prepared_after prepared) =
      register_write (machine_commit (round_core_registers core) results) R15
        (Word32.word_wrap (machine_program_address program retired + 4)).
Proof. apply machine_program_observed_retirement_effect. Qed.

Print Assumptions source_retirement_symbolic_current_file_correspondence.
