(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 PipelineControlTasks BranchControlEffects ControlBranchRetirement.
Import ListNotations.
Open Scope Z_scope.
Definition effect_program pc := if Z.eqb pc 4 then Some (OrderBranch SignedGT 0) else None.
Definition effect_occurrence := InstructionOccurrence 19 4.
Definition effect_arch less zero := OrderState (LoopState 400 (fun _=>17) zero) less false.
Definition effect_target program occurrence architectural :=
 option_map (fun pair=>order_pc (snd pair)) (branch_decode_effect program occurrence architectural).
Example effect_saved_address : effect_target effect_program effect_occurrence (effect_arch false false) = Some 0.
Proof. vm_compute; reflexivity. Qed.
Example effect_fallthrough_saved_address : effect_target effect_program effect_occurrence (effect_arch true false) = Some 8.
Proof. vm_compute; reflexivity. Qed.
Example effect_zero_flag : effect_target effect_program effect_occurrence (effect_arch false true) = Some 8.
Proof. vm_compute; reflexivity. Qed.
Example effect_renamed_occurrence : effect_target effect_program (InstructionOccurrence 0 4) (effect_arch false false) = Some 0.
Proof. vm_compute; reflexivity. Qed.
Example effect_missing_instruction : effect_target effect_program (InstructionOccurrence 19 12) (effect_arch false false) = None.
Proof. vm_compute; reflexivity. Qed.
Example effect_numeric_instruction_unsupported : effect_target (fun _=>Some (OrderBase (LoopAdd R0 R0 1)))
 effect_occurrence (effect_arch false false) = None.
Proof. vm_compute; reflexivity. Qed.
Example effect_negative_target_unsupported : effect_target (fun _=>Some (OrderBranch SignedGT (-4)))
 effect_occurrence (effect_arch false false) = None.
Proof. vm_compute; reflexivity. Qed.
Definition effect_initial (captured : order_state) : list (control_task nat order_state) :=
 [ControlReady 2%nat captured; ControlPending ControlEX 19 3%nat 999 captured; ControlReady 4%nat captured].
Definition effect_completed :=
 match branch_decode_effect effect_program effect_occurrence (effect_arch false false) with
 | None => None
 | Some (captured,next) => Some (control_round (branch_effect_advance next) 7%nat 19
    (control_round (branch_effect_advance next) 7%nat 19 (effect_initial captured)))
 end.
Example effect_stale_target_replaced_at_ex : option_map (control_redirect 19 999) effect_completed = Some 0%nat.
Proof. vm_compute; reflexivity. Qed.
Example effect_selected_snapshot_retained : option_map (control_snapshot_lookup 19) effect_completed = Some (Some 3%nat).
Proof. vm_compute; reflexivity. Qed.
Example effect_done_after_two_rounds : option_map (control_selected_done 19) effect_completed = Some true.
Proof. vm_compute; reflexivity. Qed.
Example effect_unsigned_uses_unsigned_flag :
 effect_target (fun _=>Some (OrderBranch UnsignedLO 0)) effect_occurrence
 (OrderState (LoopState 400 (fun _=>0) false) false true) = Some 0.
Proof. vm_compute; reflexivity. Qed.
