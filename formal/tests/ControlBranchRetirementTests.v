(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import PipelineControlTasks MachineRoundCore MachineRoundCoreTests
 AssemblyValueSemantics AssemblyOrderSemantics ControlBranchRetirement.
Import ListNotations.
Open Scope Z_scope.
Definition retire_ready : control_task nat nat := ControlReady 4%nat 9%nat.
Definition retire_done owner target : control_task nat nat := ControlDone owner 4%nat target 9%nat.
Definition retire_pending : control_task nat nat := ControlPending ControlMEM 7 4%nat 0 9%nat.
Definition retire_program pc := if Z.eqb pc 4 then Some (OrderBranch SignedGT 0) else None.
Definition retire_state less := OrderState (LoopState 4 (fun _=>0) false) less false.
Definition retire_published := round_test_core round_test_zero
 (MachineRoundSlots (RoundReusable RoundReady) (RoundReusable RoundReady)
 (RoundReusable RoundReady)) 19 4.
Definition retire_result less (tasks : list (control_task nat nat)) := option_map (fun result =>
 (order_pc (fst result), round_core_next_issue (snd result)))
 (control_branch_retire retire_program (retire_state less) retire_published 7 tasks).
Example retirement_slot0 : retire_result false [retire_done 7 0;retire_ready;retire_ready] = Some (0,19%nat).
Proof. vm_compute; reflexivity. Qed.
Example retirement_slot1 : retire_result false [retire_ready;retire_done 7 0;retire_ready] = Some (0,19%nat).
Proof. vm_compute; reflexivity. Qed.
Example retirement_slot2 : retire_result false [retire_ready;retire_ready;retire_done 7 0] = Some (0,19%nat).
Proof. vm_compute; reflexivity. Qed.
Example retirement_fallthrough : retire_result true [retire_ready;retire_done 7 8;retire_ready] = Some (8,19%nat).
Proof. vm_compute; reflexivity. Qed.
Example retirement_wrong_target : retire_result false [retire_ready;retire_done 7 8;retire_ready] = None.
Proof. vm_compute; reflexivity. Qed.
Example retirement_wrong_owner : retire_result false [retire_ready;retire_done 8 0;retire_ready] = None.
Proof. vm_compute; reflexivity. Qed.
Example retirement_pending_selected : retire_result false [retire_ready;retire_pending;retire_ready] = None.
Proof. vm_compute; reflexivity. Qed.
Example retirement_duplicate_completion : retire_result false [retire_done 7 0;retire_done 7 0;retire_ready] = None.
Proof. vm_compute; reflexivity. Qed.
Example retirement_pending_neighbour : retire_result false [retire_done 7 0;retire_pending;retire_ready] = None.
Proof. vm_compute; reflexivity. Qed.
Example retirement_wrong_slot_count : retire_result false [retire_done 7 0;retire_ready] = None.
Proof. vm_compute; reflexivity. Qed.
Example retirement_wrong_source_cursor :
 control_branch_retire retire_program (retire_state false)
 (round_test_core round_test_zero (round_core_slots retire_published) 19 12) 7
 [retire_ready;retire_done 7 0;retire_ready] = None.
Proof. vm_compute; reflexivity. Qed.
Example retirement_signed_negative_target_not_coerced :
 control_branch_retire (fun _=>Some (OrderBranch SignedGT (-4))) (retire_state false)
 retire_published 7 [retire_ready;retire_done 7 0;retire_ready] = None.
Proof. vm_compute; reflexivity. Qed.
