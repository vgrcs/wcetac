(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity Word32 WordShifts MachineInstructions.
Import ListNotations.
Open Scope Z_scope.

Definition instruction_test_zero : register_file Z := fun _ => 0.
Definition instruction_test_file :=
  register_write (register_write (register_write instruction_test_zero R0 (-3)) R1 5) R15 1000.
Definition instruction_test_intervals : register_file signed_interval :=
  fun key => SignedInterval (instruction_test_file key) (instruction_test_file key).
Definition instruction_test_occurrence := Some (InstructionOccurrence 7 0).

Example instruction_pc_operand_uses_saved_occurrence :
  machine_eval_concrete instruction_test_occurrence instruction_test_file
    (MachineMove R2 (MachineRegister PC)) = Some [(R2,4)].
Proof. vm_compute; reflexivity. Qed.
Example instruction_pc_abstract_operand_uses_saved_occurrence :
  machine_eval_abstract instruction_test_occurrence instruction_test_intervals
    (MachineMove R2 (MachineRegister R15)) = Some [(R2,SignedInterval 4 4)].
Proof. vm_compute; reflexivity. Qed.
Example instruction_pc_requires_occurrence :
  machine_eval_abstract None instruction_test_intervals
    (MachineMove R2 (MachineRegister PC)) = None.
Proof. vm_compute; reflexivity. Qed.
Example instruction_pc_misalignment_unknown :
  machine_eval_abstract (Some (InstructionOccurrence 7 2)) instruction_test_intervals
    (MachineMove R2 (MachineRegister PC)) = None.
Proof. vm_compute; reflexivity. Qed.
Example instruction_pc_last_supported_address :
  machine_eval_concrete (Some (InstructionOccurrence 7 4294967288)) instruction_test_file
    (MachineMove R2 (MachineRegister PC)) = Some [(R2,-4)].
Proof. vm_compute; reflexivity. Qed.
Example instruction_pc_occurrence_number_does_not_change_operand :
  machine_eval_concrete (Some (InstructionOccurrence 8 0)) instruction_test_file
    (MachineMove R2 (MachineRegister PC)) =
  machine_eval_concrete instruction_test_occurrence instruction_test_file
    (MachineMove R2 (MachineRegister PC)).
Proof. vm_compute; reflexivity. Qed.

Example instruction_rsb_reverses_operands :
  machine_eval_abstract instruction_test_occurrence instruction_test_intervals
    (MachineBinary MachineRsb R2 R0 (MachineConstant 7)) = Some [(R2,SignedInterval 10 10)].
Proof. vm_compute; reflexivity. Qed.
Example instruction_signed_overflow_wraps :
  machine_eval_abstract instruction_test_occurrence
    (fun _ => SignedInterval 2147483647 2147483647)
    (MachineBinary MachineAdd R2 R0 (MachineConstant 1)) =
    Some [(R2,SignedInterval (-2147483648) (-2147483648))].
Proof. vm_compute; reflexivity. Qed.
Example instruction_bitwise_keeps_interior_values :
  machine_eval_abstract instruction_test_occurrence (fun _ => SignedInterval 1 2)
    (MachineBinary MachineAnd R2 R0 (MachineRegister R1)) = Some [(R2,SignedInterval 0 3)].
Proof. vm_compute; reflexivity. Qed.
Example instruction_complement_reverses_interval :
  machine_eval_abstract instruction_test_occurrence (fun _ => SignedInterval (-3) 5)
    (MachineComplement R2 (MachineRegister R0)) = Some [(R2,SignedInterval (-6) 2)].
Proof. vm_compute; reflexivity. Qed.
Example instruction_bad_interval_is_unknown :
  machine_eval_abstract instruction_test_occurrence (fun _ => SignedInterval 5 4)
    (MachineMove R2 (MachineRegister R0)) = None.
Proof. vm_compute; reflexivity. Qed.
Example instruction_cpsr_numeric_source_unknown :
  machine_eval_abstract instruction_test_occurrence instruction_test_intervals
    (MachineMove R2 (MachineRegister CPSR)) = None.
Proof. vm_compute; reflexivity. Qed.
Example instruction_cpsr_numeric_destination_unknown :
  machine_eval_concrete instruction_test_occurrence instruction_test_file
    (MachineMove CPSR (MachineConstant 1)) = None.
Proof. vm_compute; reflexivity. Qed.
Example instruction_multiply_immediate_is_not_frontend_form :
  machine_eval_concrete instruction_test_occurrence instruction_test_file
    (MachineBinary MachineMul R2 R0 (MachineConstant 5)) = None.
Proof. vm_compute; reflexivity. Qed.

Example instruction_register_shift_takes_low_byte :
  machine_eval_abstract instruction_test_occurrence (fun key =>
      if Nat.eqb key 1 then SignedInterval 256 256 else SignedInterval 3 3)
    (MachineRegisterShift ShiftLSL R2 R0 R1) = Some [(R2,SignedInterval 3 3)].
Proof. vm_compute; reflexivity. Qed.
Example instruction_register_shift_joins_possible_counts :
  machine_eval_abstract instruction_test_occurrence (fun key =>
      if Nat.eqb key 1 then SignedInterval 0 1 else SignedInterval (-3) 4)
    (MachineRegisterShift ShiftASR R2 R0 R1) = Some [(R2,SignedInterval (-3) 4)].
Proof. vm_compute; reflexivity. Qed.
Example instruction_register_lsr_is_not_frontend_form :
  machine_eval_abstract instruction_test_occurrence instruction_test_intervals
    (MachineRegisterShift ShiftLSR R2 R0 R1) = None.
Proof. vm_compute; reflexivity. Qed.
Example instruction_lsl_immediate_32_unknown :
  machine_eval_abstract instruction_test_occurrence instruction_test_intervals
    (MachineImmediateShift ShiftLSL R2 R0 32) = None.
Proof. vm_compute; reflexivity. Qed.
Example instruction_asr_immediate_32_supported :
  machine_eval_abstract instruction_test_occurrence instruction_test_intervals
    (MachineImmediateShift ShiftASR R2 R0 32) = Some [(R2,SignedInterval (-1) (-1))].
Proof. vm_compute; reflexivity. Qed.

Example instruction_long_multiply_reads_original_sources :
  machine_eval_concrete instruction_test_occurrence instruction_test_file
    (MachineMultiplyLong R0 R1 R0 R1) = Some [(R0,-15); (R1,-1)].
Proof. vm_compute; reflexivity. Qed.
Example instruction_long_multiply_interval_high_word :
  machine_eval_abstract instruction_test_occurrence instruction_test_intervals
    (MachineMultiplyLong R0 R1 R0 R1) =
    Some [(R0,SignedInterval (-15) (-15));(R1,SignedInterval (-1) (-1))].
Proof. vm_compute; reflexivity. Qed.
Example instruction_long_multiply_most_negative :
  machine_eval_abstract instruction_test_occurrence (fun _ => SignedInterval (-2147483648) (-2147483648))
    (MachineMultiplyLong R0 R1 R0 R1) =
    Some [(R0,SignedInterval 0 0);(R1,SignedInterval 1073741824 1073741824)].
Proof. vm_compute; reflexivity. Qed.
Example instruction_long_multiply_aliased_destinations_unknown :
  machine_eval_abstract instruction_test_occurrence instruction_test_intervals
    (MachineMultiplyLong SL R10 R0 R1) = None.
Proof. vm_compute; reflexivity. Qed.

Example instruction_aliased_reads_and_dependencies_are_unique :
  machine_read_keys (MachineBinary MachineAdd SL R10 (MachineRegister SL)) = [10%nat] /\
  machine_write_keys (MachineBinary MachineAdd SL R10 (MachineRegister SL)) = [10%nat] /\
  machine_dependency_keys (MachineBinary MachineAdd SL R10 (MachineRegister SL)) = [10%nat].
Proof. vm_compute; auto. Qed.
Example instruction_destination_is_reserved_but_only_source_is_read :
  machine_read_keys (MachineMove R2 (MachineRegister R0)) = [0%nat] /\
  machine_dependency_keys (MachineMove R2 (MachineRegister R0)) = [2%nat;0%nat] /\
  machine_write_keys (MachineMove R2 (MachineRegister R0)) = [2%nat].
Proof. vm_compute; auto. Qed.

Definition instruction_current_file := register_write instruction_test_file R0 99.
Definition instruction_current_intervals : register_file signed_interval :=
  fun key => SignedInterval (instruction_current_file key) (instruction_current_file key).
Example instruction_retirement_does_not_restore_buffered_reads :
  option_map (fun file => (register_read file R0,register_read file R2))
    (machine_execute_concrete instruction_test_occurrence instruction_test_file instruction_current_file
      (MachineBinary MachineAdd R2 R0 (MachineConstant 1))) = Some (99,-2).
Proof. vm_compute; reflexivity. Qed.
Example instruction_abstract_retirement_does_not_restore_buffered_reads :
  option_map (fun file => (register_read file R0,register_read file R2))
    (machine_execute_abstract instruction_test_occurrence instruction_test_intervals instruction_current_intervals
      (MachineBinary MachineAdd R2 R0 (MachineConstant 1))) =
    Some (SignedInterval 99 99,SignedInterval (-2) (-2)).
Proof. vm_compute; reflexivity. Qed.
Example instruction_aliased_destination_updates_canonical_key :
  option_map (fun file => register_read file R10)
    (machine_execute_concrete instruction_test_occurrence instruction_test_file instruction_current_file
      (MachineMove SL (MachineConstant 9))) = Some 9.
Proof. vm_compute; reflexivity. Qed.

Print Assumptions machine_numeric_instruction_contains.
Print Assumptions machine_numeric_instruction_frame.
