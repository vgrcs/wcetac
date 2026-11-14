(* SPDX-License-Identifier: BSD-3-Clause
   Executable branch effects after dependency-safe decode. The occurrence
   supplies the PC; captured architectural flags supply the condition.
   Target calculation is shared with architectural semantics. The scheduling
   proof must establish that captured flags are current and older effects
   discharged. This module does not assert that premise for arbitrary tasks. *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 CollectingBranchBoundary PipelineControlTasks ControlBranchRetirement MachineRoundCore.
Import ListNotations.
Open Scope Z_scope.
Set Implicit Arguments.

Definition branch_capture occurrence architectural :=
 OrderState (LoopState (occurrence_address occurrence)
   (loop_registers (order_core architectural)) (loop_zero (order_core architectural)))
   (order_signed_less architectural) (order_unsigned_less architectural).

Definition branch_decode_effect program occurrence architectural :=
 let captured := branch_capture occurrence architectural in
 if branch_supported program (order_pc captured) then
 match order_next program captured with
 | Some next => if 0 <=? order_pc next then Some (captured,next) else None
 | None => None
 end else None.

Theorem branch_decode_effect_sound program occurrence architectural captured next :
 branch_decode_effect program occurrence architectural = Some (captured,next) ->
 captured = branch_capture occurrence architectural /\
 branch_supported program (order_pc captured) = true /\
 order_step program captured next /\ 0 <= order_pc next.
Proof.
 unfold branch_decode_effect.
 destruct (branch_supported program (order_pc (branch_capture occurrence architectural))) eqn:Hsupported; try discriminate.
 destruct (order_next program (branch_capture occurrence architectural)) eqn:Hnext; try discriminate.
 destruct (0 <=? order_pc o) eqn:Hnonnegative; try discriminate.
 intro H; inversion H; subst. apply Z.leb_le in Hnonnegative. repeat split; auto.
Qed.

Theorem branch_capture_identity occurrence architectural :
 order_pc (branch_capture occurrence architectural) = occurrence_address occurrence /\
 loop_registers (order_core (branch_capture occurrence architectural)) = loop_registers (order_core architectural) /\
 loop_zero (order_core (branch_capture occurrence architectural)) = loop_zero (order_core architectural) /\
 order_signed_less (branch_capture occurrence architectural) = order_signed_less architectural /\
 order_unsigned_less (branch_capture occurrence architectural) = order_unsigned_less architectural.
Proof. repeat split; reflexivity. Qed.

Theorem branch_capture_rename number occurrence architectural :
 branch_capture (InstructionOccurrence number (occurrence_address occurrence)) architectural =
 branch_capture occurrence architectural.
Proof. reflexivity. Qed.

(* The checked effect is installed at EX; MEM preserves it. No target or
   condition is taken from certificate evidence. *)
Definition branch_effect_advance next stage target history := match stage with
 | ControlEX => (Z.to_nat (order_pc next),next)
 | _ => (target,history)
 end.

Section Stages.
Context {Snapshot : Type}.
Theorem branch_execute_effect program occurrence architectural captured next (snapshot : Snapshot) stale :
 branch_decode_effect program occurrence architectural = Some (captured,next) ->
 control_advance_task (branch_effect_advance next) (occurrence_number occurrence)
   (ControlPending ControlEX (occurrence_number occurrence) snapshot stale captured) =
 ControlPending ControlMEM (occurrence_number occurrence) snapshot (Z.to_nat (order_pc next)) next.
Proof. intro H. simpl. now rewrite Nat.eqb_refl. Qed.

Theorem branch_mem_completion next selected (snapshot : Snapshot) :
 control_advance_task (branch_effect_advance next) selected
   (ControlPending ControlMEM selected snapshot (Z.to_nat (order_pc next)) next) =
 ControlDone selected snapshot (Z.to_nat (order_pc next)) next.
Proof. simpl. now rewrite Nat.eqb_refl. Qed.

(* Exact completion, with no guessed final target, from a decoded isolated
   occurrence. The earlier selection/flush work is outside this suffix. *)
Theorem branch_decoded_driver next selected (cache snapshot : Snapshot) before after stale captured :
 Forall control_ready before -> Forall control_ready after ->
 control_driver (branch_effect_advance next) cache selected
   (before ++ ControlPending ControlEX selected snapshot stale captured :: after) 2
   (control_rebase_ready cache before ++
    ControlDone selected snapshot (Z.to_nat (order_pc next)) next ::
    control_rebase_ready cache after).
Proof.
 intros Hb Ha. apply control_pending_context_round; auto.
 simpl. rewrite Nat.eqb_refl.
 apply control_pending_context_round; try apply control_rebase_is_ready.
 rewrite !control_rebase_idempotent. simpl. rewrite Nat.eqb_refl.
 apply control_driver_stop. rewrite control_context_done by apply control_rebase_is_ready.
 simpl. apply Nat.eqb_refl.
Qed.

Theorem branch_decoded_target program occurrence architectural captured next (cache snapshot : Snapshot)
 before after stale rounds final :
 branch_decode_effect program occurrence architectural = Some (captured,next) ->
 Forall control_ready before -> Forall control_ready after ->
 control_driver (branch_effect_advance next) cache (occurrence_number occurrence)
   (before ++ ControlPending ControlEX (occurrence_number occurrence) snapshot stale captured :: after)
   rounds final ->
 Z.of_nat (control_redirect (occurrence_number occurrence) stale final) = order_pc next.
Proof.
 intros Heffect Hb Ha Hrun.
 pose proof (branch_decoded_driver next (occurrence_number occurrence) cache snapshot stale captured Hb Ha) as Hcomplete.
 destruct (control_driver_deterministic _ _ _ _ _ _ _ _ Hrun Hcomplete) as [_ E]. subst final.
 rewrite control_done_context_redirect by apply control_rebase_is_ready.
 apply Z2Nat.id. destruct (branch_decode_effect_sound program occurrence architectural Heffect) as [_ [_ [_ Hnonnegative]]]. exact Hnonnegative.
Qed.
Theorem branch_decoded_retires program occurrence architectural captured next (cache snapshot : Snapshot)
 before after stale rounds final published :
 branch_decode_effect program occurrence architectural = Some (captured,next) ->
 Forall control_ready before -> Forall control_ready after ->
 length (before ++ ControlPending ControlEX (occurrence_number occurrence) snapshot stale captured :: after) = 3%nat ->
 round_core_fetch_pc published = occurrence_address occurrence ->
 control_driver (branch_effect_advance next) cache (occurrence_number occurrence)
   (before ++ ControlPending ControlEX (occurrence_number occurrence) snapshot stale captured :: after)
   rounds final ->
 exists slots, control_branch_retire program captured published (occurrence_number occurrence) final =
   Some (next,branch_redirect (order_pc next) (control_retired_core published slots)).
Proof.
 intros Heffect Hb Ha Hlen Hpc Hrun.
 destruct (@control_driver_completion_decodes Snapshot order_state (branch_effect_advance next) cache
   (occurrence_number occurrence) before after ControlEX snapshot stale captured rounds final Hb Ha Hlen Hrun)
   as [target [slots Hslots]].
 exists slots.
 pose proof (@branch_decoded_target program occurrence architectural captured next cache snapshot before after stale rounds final Heffect Hb Ha Hrun) as Htarget.
 rewrite (control_completed_target (occurrence_number occurrence) final stale Hslots) in Htarget.
 destruct (branch_decode_effect_sound program occurrence architectural Heffect) as [Hcapture [Hsupported [Hnext Hnonnegative]]].
 unfold control_branch_retire. rewrite Hslots,Hsupported.
 assert (Hcursor : round_core_fetch_pc published = order_pc captured).
 { rewrite Hcapture. exact Hpc. }
 rewrite Hcursor, Z.eqb_refl. simpl.
 unfold order_step in Hnext. rewrite Hnext,Htarget,Z.eqb_refl. reflexivity.
Qed.

End Stages.

(* A supported conditional branch has a total target calculation whenever both
   possible addresses are in the nonnegative address profile. No architectural
   cursor equality, drained slots, or retirement premise is needed at decode. *)
Theorem branch_decode_effect_progress program occurrence architectural condition target :
 program (occurrence_address occurrence) = Some (OrderBranch condition target) ->
 0 <= occurrence_address occurrence + 4 -> 0 <= target ->
 exists captured next,
 branch_decode_effect program occurrence architectural = Some (captured,next).
Proof.
 intros Hlookup Hfall Htarget.
 unfold branch_decode_effect,branch_supported,order_next,branch_capture.
 cbn [order_pc order_core loop_pc]. rewrite Hlookup.
 cbn [order_core loop_zero order_signed_less order_unsigned_less].
 destruct (order_condition_test condition (loop_zero (order_core architectural))
 (order_signed_less architectural) (order_unsigned_less architectural));
 cbn [order_pc order_core loop_pc].
 - assert (E : (0 <=? target) = true) by (apply Z.leb_le; exact Htarget).
   rewrite E. eauto.
 - assert (E : (0 <=? occurrence_address occurrence + 4) = true) by (apply Z.leb_le; exact Hfall).
   rewrite E. eauto.
Qed.
