(* SPDX-License-Identifier: BSD-3-Clause
   Flag-dependency checking for the supported architectural instruction set.
   The pending occurrence list must be derived from all live machine slots;
   it is not certificate authority. This module proves decision stability,
   not preservation of architectural registers or permission to flush older work. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 BranchControlEffects CollectingBranchBoundary MachineRoundCore.
Import ListNotations.
Set Implicit Arguments.

Definition order_flags s := (loop_zero (order_core s),order_signed_less s,order_unsigned_less s).
Definition order_writes_flags instruction := match instruction with
 | OrderBase base => match order_comparison base with Some _ => true | None => false end
 | OrderBranch _ _ => false
 end.

Lemma order_nonwriter_preserves_flags program s t instruction :
 program (order_pc s) = Some instruction -> order_writes_flags instruction = false ->
 order_step program s t -> order_flags s = order_flags t.
Proof.
 intros Hlookup Hwrite Hstep. unfold order_step,order_next in Hstep. rewrite Hlookup in Hstep.
 destruct instruction as [base|condition target].
 - destruct base; simpl in Hwrite; try discriminate;
   cbn [loop_next] in Hstep;
   repeat match type of Hstep with context [if ?test then _ else _] => destruct test eqn:? end;
   inversion Hstep; subst; unfold order_flags; simpl; congruence.
 - destruct (order_condition_test condition (loop_zero (order_core s)) (order_signed_less s) (order_unsigned_less s));
   inversion Hstep; subst; unfold order_flags; simpl; congruence.
Qed.

Definition branch_flag_clear_one program selected occurrence :=
 if (occurrence_number occurrence <? selected)%nat then
 match program (occurrence_address occurrence) with
 | Some instruction => negb (order_writes_flags instruction)
 | None => false
 end else true.
Definition branch_flags_clear program selected pending :=
 forallb (branch_flag_clear_one program selected) pending.

Theorem branch_flags_clear_older program selected pending occurrence :
 branch_flags_clear program selected pending = true -> In occurrence pending ->
 (occurrence_number occurrence < selected)%nat ->
 exists instruction, program (occurrence_address occurrence) = Some instruction /\
 order_writes_flags instruction = false.
Proof.
 intros Hclear Hin Holder. unfold branch_flags_clear in Hclear.
 apply forallb_forall with (x:=occurrence) in Hclear; auto.
 unfold branch_flag_clear_one in Hclear.
 assert (Hlt : (occurrence_number occurrence <? selected)%nat = true) by (apply Nat.ltb_lt; assumption).
 rewrite Hlt in Hclear. destruct (program (occurrence_address occurrence)) as [instruction|] eqn:Hlookup; try discriminate.
 exists instruction. split; [reflexivity|]. now apply negb_true_iff in Hclear.
Qed.

Theorem branch_flags_clear_retirement program selected pending occurrence s t :
 branch_flags_clear program selected pending = true -> In occurrence pending ->
 (occurrence_number occurrence < selected)%nat -> order_pc s = occurrence_address occurrence ->
 order_step program s t -> order_flags s = order_flags t.
Proof.
 intros Hclear Hin Holder Hpc Hstep.
 destruct (@branch_flags_clear_older program selected pending occurrence Hclear Hin Holder) as [instruction [Hlookup Hwrite]].
 eapply order_nonwriter_preserves_flags; eauto. now rewrite Hpc.
Qed.

Inductive branch_older_retirements program selected pending : order_state -> order_state -> Prop :=
| branch_older_nil state : branch_older_retirements program selected pending state state
| branch_older_cons occurrence state middle final :
 In occurrence pending -> (occurrence_number occurrence < selected)%nat ->
 order_pc state = occurrence_address occurrence -> order_step program state middle ->
 branch_older_retirements program selected pending middle final ->
 branch_older_retirements program selected pending state final.

Theorem branch_flags_clear_prefix program selected pending state final :
 branch_flags_clear program selected pending = true ->
 branch_older_retirements program selected pending state final ->
 order_flags state = order_flags final.
Proof.
 intros Hclear Hrun. induction Hrun; [reflexivity|].
 transitivity (order_flags middle); auto. eapply branch_flags_clear_retirement; eauto.
Qed.

Definition branch_target_observation program occurrence state :=
 option_map order_pc (order_next program (branch_capture occurrence state)).

Theorem branch_target_only_flags program occurrence s t :
 branch_supported program (occurrence_address occurrence) = true ->
 order_flags s = order_flags t ->
 branch_target_observation program occurrence s = branch_target_observation program occurrence t.
Proof.
 intros Hsupported Hflags. unfold order_flags in Hflags. inversion Hflags.
 unfold branch_target_observation,order_next,branch_capture.
 cbn [order_pc order_core loop_pc].
 unfold branch_supported in Hsupported.
 destruct (program (occurrence_address occurrence)) as [[base|condition target]|]; try discriminate.
 cbn [order_core loop_zero order_signed_less order_unsigned_less].
 match goal with |- context [order_condition_test condition ?z ?sl ?ul] =>
   assert (E : order_condition_test condition (loop_zero (order_core s)) (order_signed_less s) (order_unsigned_less s) =
     order_condition_test condition (loop_zero (order_core t)) (order_signed_less t) (order_unsigned_less t)) by congruence;
   rewrite E end.
 destruct (order_condition_test condition (loop_zero (order_core t)) (order_signed_less t) (order_unsigned_less t)); reflexivity.
Qed.

Theorem branch_capture_decision_stable program occurrence pending state final :
 branch_supported program (occurrence_address occurrence) = true ->
 branch_flags_clear program (occurrence_number occurrence) pending = true ->
 branch_older_retirements program (occurrence_number occurrence) pending state final ->
 branch_target_observation program occurrence state = branch_target_observation program occurrence final.
Proof.
 intros Hsupported Hclear Hrun. apply branch_target_only_flags; auto.
 eapply branch_flags_clear_prefix; eauto.
Qed.

(* Derive the inventory from all three slots. Reusable slots have no pending
   effect; no list supplied by a certificate can omit an active writer. *)
Definition branch_pending_occurrences slots :=
 flat_map (fun slot => match slot with
   | RoundReusable _ => []
   | RoundActive task => [round_core_task_occurrence task]
   end) (machine_round_slot_list slots).
Definition branch_machine_flags_clear program selected slots :=
 branch_flags_clear program selected (branch_pending_occurrences slots).

Lemma branch_pending_active slots task :
 In (RoundActive task) (machine_round_slot_list slots) ->
 In (round_core_task_occurrence task) (branch_pending_occurrences slots).
Proof.
 intro Hin. unfold branch_pending_occurrences. apply in_flat_map.
 exists (RoundActive task). split; auto. simpl; auto.
Qed.

Theorem branch_machine_flags_clear_active program selected slots task :
 branch_machine_flags_clear program selected slots = true ->
 In (RoundActive task) (machine_round_slot_list slots) ->
 (occurrence_number (round_core_task_occurrence task) < selected)%nat ->
 exists instruction, program (occurrence_address (round_core_task_occurrence task)) = Some instruction /\
 order_writes_flags instruction = false.
Proof.
 intros Hclear Hin Holder. eapply branch_flags_clear_older; eauto using branch_pending_active.
Qed.

Inductive branch_decode_status :=
 | BranchWaitForFlags
 | BranchDecodeUnsupported
 | BranchDecoded (captured next : order_state).
Definition branch_decode_with_dependencies program occurrence architectural slots :=
 if branch_machine_flags_clear program (occurrence_number occurrence) slots then
 match branch_decode_effect program occurrence architectural with
 | Some (captured,next) => BranchDecoded captured next
 | None => BranchDecodeUnsupported
 end else BranchWaitForFlags.

Theorem branch_decode_with_dependencies_checked program occurrence architectural slots captured next :
 branch_decode_with_dependencies program occurrence architectural slots = BranchDecoded captured next ->
 branch_machine_flags_clear program (occurrence_number occurrence) slots = true /\
 branch_decode_effect program occurrence architectural = Some (captured,next).
Proof.
 unfold branch_decode_with_dependencies.
 destruct (branch_machine_flags_clear program (occurrence_number occurrence) slots) eqn:Hclear; try discriminate.
 destruct (branch_decode_effect program occurrence architectural) as [[a b]|] eqn:Heffect; try discriminate.
 intro H. inversion H; subst. auto.
Qed.

Theorem branch_machine_pending_writer_blocks program selected slots task instruction :
 In (RoundActive task) (machine_round_slot_list slots) ->
 (occurrence_number (round_core_task_occurrence task) < selected)%nat ->
 program (occurrence_address (round_core_task_occurrence task)) = Some instruction ->
 order_writes_flags instruction = true ->
 branch_machine_flags_clear program selected slots = false.
Proof.
 intros Hin Holder Hlookup Hwriter.
 destruct (branch_machine_flags_clear program selected slots) eqn:Hclear; auto.
 destruct (@branch_machine_flags_clear_active program selected slots task Hclear Hin Holder) as [other [Hother Hnonwriter]].
 rewrite Hlookup in Hother. inversion Hother; subst. congruence.
Qed.
