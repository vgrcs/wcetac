(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore MachineRoundCoreTests BranchFlagDependencies MachineComparisonCommit.
Import ListNotations.
Open Scope Z_scope.
Definition commit_program pc := if pc =? 0 then Some (OrderBase (LoopCompareZero R0))
 else if pc =? 4 then Some (OrderBranch SignedGT 0) else None.
Definition commit_current := register_write round_test_zero R1 99.
Definition commit_state := OrderState (LoopState 0 commit_current false) false false.
Definition commit_compare := round_test_task RoundMEM 2 0 round_test_zero [].
Definition commit_branch := round_test_task RoundDI 3 4 round_test_zero [].
Definition commit_slots := MachineRoundSlots (RoundActive commit_compare)
 (RoundActive commit_branch) (RoundReusable RoundReady).
Definition commit_core := round_test_core commit_current commit_slots 4 8.
Definition commit_status (result : option (order_state * machine_round_core * machine_round_observation * branch_decode_status)) := option_map (fun tuple=>match tuple with
 | (state,core,event,status) => match status with
   | BranchDecoded captured next => Some (order_pc next,loop_registers (order_core next) 1%nat)
   | _ => None end end) result.
Example compare_branch_waits_for_flags : machine_branch_decode_slot commit_program commit_state commit_core 1 = Some BranchWaitForFlags.
Proof. vm_compute; reflexivity. Qed.
Example compare_then_branch_uses_published_flags : commit_status
 (machine_comparison_then_branch commit_program commit_state commit_core 0 1) = Some (Some (8,99)).
Proof. vm_compute; reflexivity. Qed.
Example compare_preserves_current_registers_not_old_snapshot :
 option_map (fun tuple=>match tuple with (state,core,event)=>
 (loop_registers (order_core state) 1%nat,round_core_registers core 1%nat) end)
 (machine_comparison_commit commit_program commit_state commit_core 0) = Some (99,99).
Proof. vm_compute; reflexivity. Qed.
Example compare_preserves_fetch_cursor_and_counters :
 option_map (fun tuple=>match tuple with (state,core,event)=>
 (round_core_fetch_pc core,round_core_next_issue core,round_core_next_request core) end)
 (machine_comparison_commit commit_program commit_state commit_core 0) = Some (8,4%nat,7%nat).
Proof. vm_compute; reflexivity. Qed.
Example compare_slot_consumed :
 option_map (fun tuple=>match tuple with (state,core,event)=>round_core_slot0 (round_core_slots core) end)
 (machine_comparison_commit commit_program commit_state commit_core 0) = Some (RoundReusable RoundOldDone).
Proof. vm_compute; reflexivity. Qed.
Example compare_invalid_index : machine_comparison_commit commit_program commit_state commit_core 3 = None.
Proof. vm_compute; reflexivity. Qed.
Example compare_cannot_retire_di : machine_comparison_commit commit_program commit_state commit_core 1 = None.
Proof. vm_compute; reflexivity. Qed.
Example compare_stale_operand_not_published : machine_comparison_commit commit_program
 (OrderState (LoopState 0 (register_write commit_current R0 7) false) false false) commit_core 0 = None.
Proof. vm_compute; reflexivity. Qed.
Example compare_incorrect_architectural_cursor : machine_comparison_commit commit_program
 (OrderState (LoopState 12 commit_current false) false false) commit_core 0 = None.
Proof. vm_compute; reflexivity. Qed.
Example compare_waits_for_older_task : machine_comparison_commit commit_program commit_state
 (round_test_core commit_current (MachineRoundSlots (RoundActive commit_compare)
 (RoundActive (round_test_task RoundEX 1 8 round_test_zero [])) (RoundActive commit_branch)) 4 12) 0 = None.
Proof. vm_compute; reflexivity. Qed.
Example compare_immediate_wraps_word :
 option_map order_flags (comparison_task_commit
   (fun _=>Some (OrderBase (LoopCompareImmediate R0 4294967296))) commit_compare commit_state) = Some (true,false,false).
Proof. vm_compute; reflexivity. Qed.
Example compare_unsigned_differs_from_signed :
 option_map order_flags (comparison_task_commit
   (fun _=>Some (OrderBase (LoopCompareImmediate R0 1)))
   (round_test_task RoundMEM 2 0 (register_write round_test_zero R0 (-1)) [])
   (OrderState (LoopState 0 (register_write commit_current R0 (-1)) false) false false)) = Some (false,true,false).
Proof. vm_compute; reflexivity. Qed.
Example compare_retirement_slot1 :
 option_map (fun tuple=>match tuple with (state,core,event)=>order_flags state end)
 (machine_comparison_commit commit_program commit_state
  (round_test_core commit_current (MachineRoundSlots (RoundActive commit_branch)
   (RoundActive commit_compare) (RoundReusable RoundReady)) 4 8) 1) = Some (true,false,false).
Proof. vm_compute; reflexivity. Qed.
Example compare_retirement_slot2 :
 option_map (fun tuple=>match tuple with (state,core,event)=>order_flags state end)
 (machine_comparison_commit commit_program commit_state
  (round_test_core commit_current (MachineRoundSlots (RoundActive commit_branch)
   (RoundReusable RoundReady) (RoundActive commit_compare)) 4 8) 2) = Some (true,false,false).
Proof. vm_compute; reflexivity. Qed.
Example compare_retired_pc_distinct_from_fetch_cursor :
 option_map (fun tuple=>match tuple with (state,core,event)=>
 (register_read (round_core_registers core) R15,round_core_fetch_pc core) end)
 (machine_comparison_commit commit_program commit_state commit_core 0) = Some (4,8).
Proof. vm_compute; reflexivity. Qed.
