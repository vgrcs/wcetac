(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore MachineRoundCoreTests BranchControlEffects BranchFlagDependencies.
Import ListNotations.
Open Scope Z_scope.
Definition flag_program pc := if pc =? 0 then Some (OrderBase (LoopCompareZero R0))
 else if pc =? 4 then Some (OrderBranch SignedGT 0)
 else if pc =? 8 then Some (OrderBase (LoopAdd R0 R0 1)) else None.
Definition flag_writer := round_test_task RoundMEM 2 0 round_test_zero [].
Definition flag_nonwriter := round_test_task RoundEX 2 8 round_test_zero [].
Definition flag_ready := RoundReusable RoundReady.
Example older_compare_blocks : branch_machine_flags_clear flag_program 3
 (MachineRoundSlots (RoundActive flag_writer) flag_ready flag_ready) = false.
Proof. vm_compute; reflexivity. Qed.
Example older_compare_slot1_blocks : branch_machine_flags_clear flag_program 3
 (MachineRoundSlots flag_ready (RoundActive flag_writer) flag_ready) = false.
Proof. vm_compute; reflexivity. Qed.
Example older_compare_slot2_blocks : branch_machine_flags_clear flag_program 3
 (MachineRoundSlots flag_ready flag_ready (RoundActive flag_writer)) = false.
Proof. vm_compute; reflexivity. Qed.
Example older_add_preserves_flags : branch_machine_flags_clear flag_program 3
 (MachineRoundSlots flag_ready (RoundActive flag_nonwriter) flag_ready) = true.
Proof. vm_compute; reflexivity. Qed.
Example younger_compare_not_older_dependency : branch_flags_clear flag_program 3 [InstructionOccurrence 4 0] = true.
Proof. vm_compute; reflexivity. Qed.
Example unknown_older_instruction_blocks : branch_flags_clear flag_program 3 [InstructionOccurrence 2 12] = false.
Proof. vm_compute; reflexivity. Qed.
Example repeated_address_uses_occurrence_order : branch_flags_clear flag_program 3
 [InstructionOccurrence 4 0;InstructionOccurrence 2 0] = false.
Proof. vm_compute; reflexivity. Qed.
Definition flag_initial := OrderState (LoopState 0 (fun _=>0) false) false false.
Definition flag_branch := InstructionOccurrence 3 4.
Example capture_before_comparison_is_wrong :
 branch_target_observation flag_program flag_branch flag_initial = Some 0 /\
 option_map (branch_target_observation flag_program flag_branch) (order_next flag_program flag_initial) = Some (Some 8).
Proof. vm_compute; split; reflexivity. Qed.
Definition flag_add_initial := OrderState (LoopState 8 (fun _=>0) false) false false.
Example older_add_changes_register_but_not_decision :
 option_map (fun s=>loop_registers (order_core s) 0%nat) (order_next flag_program flag_add_initial) = Some 1 /\
 option_map (branch_target_observation flag_program flag_branch) (order_next flag_program flag_add_initial) = Some (Some 0).
Proof. vm_compute; split; reflexivity. Qed.
Example immediate_compare_is_writer : order_writes_flags (OrderBase (LoopCompareImmediate SL 17)) = true.
Proof. reflexivity. Qed.
Example decode_waits_for_flags : branch_decode_with_dependencies flag_program flag_branch flag_initial
 (MachineRoundSlots flag_ready (RoundActive flag_writer) flag_ready) = BranchWaitForFlags.
Proof. vm_compute; reflexivity. Qed.
Example decode_after_comparison_uses_new_flags :
 option_map (fun committed=>branch_decode_with_dependencies flag_program flag_branch committed
   (MachineRoundSlots flag_ready (RoundReusable RoundOldDone) flag_ready))
 (order_next flag_program flag_initial) =
 Some (BranchDecoded (OrderState (LoopState 4 (fun _=>0) true) false false)
   (OrderState (LoopState 8 (fun _=>0) true) false false)).
Proof. vm_compute; reflexivity. Qed.
