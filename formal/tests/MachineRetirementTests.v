(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith QArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineOwnership MachineRetirement.
Import ListNotations.
Open Scope Z_scope.

Definition retirement_test_occ := InstructionOccurrence 3 0.
Definition retirement_test_image instruction : retirement_image :=
  fun address => if Z.eqb address 0 then Some instruction else None.
Definition retirement_test_concrete : register_file Z := fun key =>
  if Nat.eqb key 0 then 2 else if Nat.eqb key 14 then 16 else if Nat.eqb key 15 then 1000 else 0.
Definition retirement_test_abstract : register_file signed_interval :=
  fun key => SignedInterval (retirement_test_concrete key) (retirement_test_concrete key).
Definition retirement_observe_concrete (result : option (retirement_result Z)) := option_map (fun retired =>
  (retirement_next_pc retired, register_read (retirement_registers retired) R2,
   register_read (retirement_registers retired) R15)) result.
Definition retirement_observe_abstract (result : option (retirement_result signed_interval)) := option_map (fun retired =>
  (retirement_next_pc retired, register_read (retirement_registers retired) R2,
   register_read (retirement_registers retired) R15)) result.
Definition retirement_add := RetirementNumeric (MachineBinary MachineAdd R2 R0 (MachineConstant 1)).

Example retirement_ordinary_add_advances_pc :
  retirement_observe_concrete (retirement_execute_concrete (retirement_test_image retirement_add)
    retirement_test_occ retirement_test_concrete retirement_test_concrete 4) = Some (4,3,4).
Proof. vm_compute; reflexivity. Qed.
Example retirement_ordinary_add_abstract_advances_pc :
  retirement_observe_abstract (retirement_execute_abstract (retirement_test_image retirement_add)
    retirement_test_occ retirement_test_abstract retirement_test_abstract 4) =
    Some (4,SignedInterval 3 3,SignedInterval 4 4).
Proof. vm_compute; reflexivity. Qed.
Example retirement_source_pc_is_distinct_from_successor_role :
  retirement_observe_concrete (retirement_execute_concrete
    (retirement_test_image (RetirementNumeric (MachineMove R2 (MachineRegister PC))))
    retirement_test_occ retirement_test_concrete retirement_test_concrete 4) = Some (4,4,4).
Proof. vm_compute; reflexivity. Qed.
Example retirement_source_pc_alias_matches :
  retirement_observe_abstract (retirement_execute_abstract
    (retirement_test_image (RetirementNumeric (MachineMove R2 (MachineRegister R15))))
    retirement_test_occ retirement_test_abstract retirement_test_abstract 4) =
    Some (4,SignedInterval 4 4,SignedInterval 4 4).
Proof. vm_compute; reflexivity. Qed.
Example retirement_explicit_pc_uses_computed_target :
  retirement_observe_concrete (retirement_execute_concrete
    (retirement_test_image (RetirementNumeric (MachineMove PC (MachineConstant 12))))
    retirement_test_occ retirement_test_concrete retirement_test_concrete 12) = Some (12,0,12).
Proof. vm_compute; reflexivity. Qed.
Example retirement_computed_target_cannot_be_overwritten_by_continuation :
  retirement_execute_abstract
    (retirement_test_image (RetirementNumeric (MachineMove R15 (MachineConstant 12))))
    retirement_test_occ retirement_test_abstract retirement_test_abstract 4 = None.
Proof. vm_compute; reflexivity. Qed.
Example retirement_nonsingleton_pc_is_unknown_even_if_expected_inside :
  retirement_execute_abstract
    (retirement_test_image (RetirementNumeric (MachineMove R15 (MachineRegister R0))))
    retirement_test_occ (fun _ => SignedInterval 4 8) retirement_test_abstract 4 = None.
Proof. vm_compute; reflexivity. Qed.
Example retirement_numeric_pc_read_then_write_uses_occurrence :
  retirement_observe_abstract (retirement_execute_abstract
    (retirement_test_image (RetirementNumeric (MachineBinary MachineAdd PC PC (MachineConstant 4))))
    retirement_test_occ retirement_test_abstract retirement_test_abstract 8) =
    Some (8,SignedInterval 0 0,SignedInterval 8 8).
Proof. vm_compute; reflexivity. Qed.
Example retirement_computed_lr_operand_matches_continuation :
  retirement_observe_concrete (retirement_execute_concrete
    (retirement_test_image (RetirementNumeric (MachineMove PC (MachineRegister LR))))
    retirement_test_occ retirement_test_concrete retirement_test_concrete 16) = Some (16,0,16).
Proof. vm_compute; reflexivity. Qed.
Example retirement_different_lr_operand_does_not_match_continuation :
  retirement_execute_abstract
    (retirement_test_image (RetirementNumeric (MachineMove PC (MachineRegister LR))))
    retirement_test_occ retirement_test_abstract retirement_test_abstract 12 = None.
Proof. vm_compute; reflexivity. Qed.

Example retirement_branch_offset_is_relative_to_instruction :
  retirement_observe_concrete (retirement_execute_concrete
    (retirement_test_image (RetirementBranch 12))
    retirement_test_occ retirement_test_concrete retirement_test_concrete 12) = Some (12,0,12).
Proof. vm_compute; reflexivity. Qed.
Example retirement_branch_to_same_address_retains_target :
  retirement_observe_abstract (retirement_execute_abstract
    (retirement_test_image (RetirementBranch 0))
    retirement_test_occ retirement_test_abstract retirement_test_abstract 0) =
    Some (0,SignedInterval 0 0,SignedInterval 0 0).
Proof. vm_compute; reflexivity. Qed.
Example retirement_negative_branch_offset :
  option_map retirement_next_pc (retirement_execute_concrete
    (fun address => if Z.eqb address 4 then Some (RetirementBranch (-4)) else None)
    (InstructionOccurrence 4 4) retirement_test_concrete retirement_test_concrete 0) = Some 0.
Proof. vm_compute; reflexivity. Qed.
Example retirement_branch_link_saves_pc_operand :
  option_map (fun retired =>
    (retirement_next_pc retired, register_read (retirement_registers retired) LR))
    (retirement_execute_concrete (retirement_test_image (RetirementBranchLink 12))
      retirement_test_occ retirement_test_concrete retirement_test_concrete 12) = Some (12,4).
Proof. vm_compute; reflexivity. Qed.
Example retirement_branch_link_abstract_saves_pc_operand :
  option_map (fun retired =>
    (retirement_next_pc retired, register_read (retirement_registers retired) R14))
    (retirement_execute_abstract (retirement_test_image (RetirementBranchLink 12))
      retirement_test_occ retirement_test_abstract retirement_test_abstract 12) =
    Some (12,SignedInterval 4 4).
Proof. vm_compute; reflexivity. Qed.

Example retirement_no_current_pc_dependency_for_sequential_target :
  retirement_observe_concrete (retirement_execute_concrete (retirement_test_image retirement_add)
    retirement_test_occ retirement_test_concrete (register_write retirement_test_concrete R15 0) 4) =
    Some (4,3,4).
Proof. vm_compute; reflexivity. Qed.
Example retirement_current_registers_not_restored_from_old_operand_reads :
  option_map (fun retired =>
    (register_read (retirement_registers retired) R0, register_read (retirement_registers retired) R2))
    (retirement_execute_concrete (retirement_test_image retirement_add)
      retirement_test_occ retirement_test_concrete (register_write retirement_test_concrete R0 99) 4) =
    Some (99,3).
Proof. vm_compute; reflexivity. Qed.
Example retirement_aliased_destination_updates_architectural_key :
  option_map (fun retired => register_read (retirement_registers retired) R10)
    (retirement_execute_concrete
      (retirement_test_image (RetirementNumeric (MachineMove SL (MachineConstant 9))))
      retirement_test_occ retirement_test_concrete retirement_test_concrete 4) = Some 9.
Proof. vm_compute; reflexivity. Qed.

Example retirement_wrong_expected_target_fails :
  retirement_execute_abstract (retirement_test_image retirement_add)
    retirement_test_occ retirement_test_abstract retirement_test_abstract 8 = None.
Proof. vm_compute; reflexivity. Qed.
Example retirement_out_of_word_expected_target_fails :
  retirement_execute_abstract (retirement_test_image retirement_add)
    retirement_test_occ retirement_test_abstract retirement_test_abstract 4294967300 = None.
Proof. vm_compute; reflexivity. Qed.
Example retirement_negative_expected_target_fails :
  retirement_execute_abstract (retirement_test_image retirement_add)
    retirement_test_occ retirement_test_abstract retirement_test_abstract (-4) = None.
Proof. vm_compute; reflexivity. Qed.
Example retirement_missing_image_instruction_is_unknown :
  retirement_execute_abstract (fun _ => None)
    retirement_test_occ retirement_test_abstract retirement_test_abstract 4 = None.
Proof. vm_compute; reflexivity. Qed.
Example retirement_image_instruction_controls_actual_operation :
  retirement_execute_abstract (retirement_test_image (RetirementBranch 12))
    retirement_test_occ retirement_test_abstract retirement_test_abstract 4 = None.
Proof. vm_compute; reflexivity. Qed.
Example retirement_malformed_numeric_image_instruction_is_unknown :
  retirement_execute_abstract
    (retirement_test_image (RetirementNumeric (MachineMove CPSR (MachineConstant 1))))
    retirement_test_occ retirement_test_abstract retirement_test_abstract 4 = None.
Proof. vm_compute; reflexivity. Qed.
Example retirement_misaligned_occurrence_is_unknown :
  retirement_execute_abstract (fun _ => Some retirement_add)
    (InstructionOccurrence 3 2) retirement_test_abstract retirement_test_abstract 6 = None.
Proof. vm_compute; reflexivity. Qed.
Example retirement_last_word_occurrence_is_outside_existing_admission :
  retirement_execute_abstract (fun _ => Some retirement_add)
    (InstructionOccurrence 3 4294967292) retirement_test_abstract retirement_test_abstract 0 = None.
Proof. vm_compute; reflexivity. Qed.
Example retirement_large_sequential_target_uses_unsigned_address :
  option_map (fun retired =>
    (retirement_next_pc retired, register_read (retirement_registers retired) R15))
    (retirement_execute_concrete (fun _ => Some retirement_add)
      (InstructionOccurrence 3 4294967288) retirement_test_concrete retirement_test_concrete 4294967292) =
    Some (4294967292,-4).
Proof. vm_compute; reflexivity. Qed.
Example retirement_repeated_occurrences_keep_same_instruction_effect :
  retirement_lookup (retirement_test_image retirement_add) (InstructionOccurrence 31 0) =
    retirement_lookup (retirement_test_image retirement_add) (InstructionOccurrence 3 0).
Proof. vm_compute; reflexivity. Qed.

Example retirement_numeric_slot_mask_comes_from_image :
  slot_reservations (retirement_image_effects (retirement_test_image retirement_add))
    (MachineLive OwnMemory retirement_test_occ 0%nat 4 0%Q) = [2%nat;0%nat].
Proof. vm_compute; reflexivity. Qed.
Example retirement_read_pc_is_reserved_but_not_explicit_write :
  retirement_reservation_names (RetirementNumeric (MachineMove R2 (MachineRegister PC))) = [R2;PC] /\
  retirement_write_names (RetirementNumeric (MachineMove R2 (MachineRegister PC))) = [R2] /\
  retirement_writes_pc (RetirementNumeric (MachineMove R2 (MachineRegister PC))) = false.
Proof. vm_compute; auto. Qed.
Example retirement_branch_link_keeps_existing_empty_reservations :
  retirement_reservation_names (RetirementBranchLink 12) = [] /\
  retirement_write_names (RetirementBranchLink 12) = [R14;R15].
Proof. split; reflexivity. Qed.
Example retirement_pc_alias_is_computed_writer :
  retirement_writes_pc (RetirementNumeric (MachineMove PC (MachineConstant 12))) = true.
Proof. reflexivity. Qed.

Print Assumptions retirement_execution_contains.
Print Assumptions retirement_architectural_frame.
Print Assumptions retirement_expected_only_filters.
Print Assumptions retirement_numeric_writes_reserved.
