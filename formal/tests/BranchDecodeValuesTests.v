(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues
 AssemblyOrderSemantics AssemblyOrderValues MachineRoundCore MachineRoundCoreTests
 BranchControlEffects BranchFlagDependencies MachineComparisonCommit BranchDecodeValues.
Import ListNotations.
Open Scope Z_scope.
Definition decode_program pc := if pc =? 0 then Some (OrderBase (LoopAdd R1 R1 1))
 else if pc =? 4 then Some (OrderBranch SignedLT 0) else None.
Definition decode_state := OrderState (LoopState 0 round_test_zero false) true false.
Definition decode_task := round_test_task RoundDI 3 4 round_test_zero [].
Definition decode_older := round_test_task RoundEX 2 0 round_test_zero [].
Definition decode_core := round_test_core round_test_zero
 (MachineRoundSlots (RoundActive decode_older) (RoundActive decode_task)
 (RoundReusable RoundReady)) 4 12.
Definition decode_target status := match status with
 | Some (BranchDecoded captured next) => Some (order_pc captured,order_pc next)
 | _ => None end.
Example decode_uses_occurrence_not_architectural_or_fetch_cursor :
 decode_target (machine_branch_decode_slot decode_program decode_state decode_core 1) = Some (4,0).
Proof. vm_compute. reflexivity. Qed.
Example decode_allows_older_nonflag_work :
 branch_machine_flags_clear decode_program 3 (round_core_slots decode_core) = true.
Proof. vm_compute. reflexivity. Qed.
Example decode_older_comparison_waits :
 machine_branch_decode_slot (fun pc=>if pc =? 0 then Some (OrderBase (LoopCompareZero R0))
 else decode_program pc) decode_state decode_core 1 = Some BranchWaitForFlags.
Proof. vm_compute. reflexivity. Qed.
Example decode_unknown_older_instruction_waits :
 machine_branch_decode_slot (fun pc=>if pc =? 0 then None else decode_program pc)
 decode_state decode_core 1 = Some BranchWaitForFlags.
Proof. vm_compute. reflexivity. Qed.
Example decode_invalid_target_is_unsupported_not_stall :
 machine_branch_decode_slot (fun pc=>if pc =? 4 then Some (OrderBranch SignedLT (-4))
 else decode_program pc) decode_state decode_core 1 = Some BranchDecodeUnsupported.
Proof. vm_compute. reflexivity. Qed.
Definition decode_abstract := OrderValue (ValueState 0 (fun _=>value_top) false) None None.
Example decode_calculated_targets_keep_both_conditions :
 option_map (map (fun a=>value_pc (order_value_core a)))
 (branch_value_targets decode_program (round_core_task_occurrence decode_task) decode_abstract) =
 Some [8;8;0;0].
Proof. vm_compute. reflexivity. Qed.
Example decode_abstract_capture_keeps_registers_and_flags :
 value_registers (order_value_core (branch_value_capture (round_core_task_occurrence decode_task) decode_abstract)) =
 value_registers (order_value_core decode_abstract) /\
 order_value_signed (branch_value_capture (round_core_task_occurrence decode_task) decode_abstract) = None.
Proof. split; reflexivity. Qed.

Example decode_target_survives_older_register_update :
 option_map (fun state=>
 (register_read (loop_registers (order_core state)) R1,
 decode_target (machine_branch_decode_slot decode_program state decode_core 1)))
 (order_next decode_program decode_state) = Some (1,Some (4,0)).
Proof. vm_compute. reflexivity. Qed.
Example decode_slot_zero_with_older_work_in_slot_two :
 decode_target (machine_branch_decode_slot decode_program decode_state
 (round_test_core round_test_zero (MachineRoundSlots (RoundActive decode_task)
 (RoundReusable RoundReady) (RoundActive decode_older)) 4 12) 0) = Some (4,0).
Proof. vm_compute. reflexivity. Qed.
Example decode_slot_two_with_older_work_in_slot_one :
 decode_target (machine_branch_decode_slot decode_program decode_state
 (round_test_core round_test_zero (MachineRoundSlots (RoundReusable RoundReady)
 (RoundActive decode_older) (RoundActive decode_task)) 4 12) 2) = Some (4,0).
Proof. vm_compute. reflexivity. Qed.
