(* SPDX-License-Identifier: BSD-3-Clause
   Online resource execution for the supported blocking machine. The resource
   retains its rotation and last finish. Idle arbitration is performed by
   rr_fifo before the next request, exactly as in the existing RR semantics.
   This is a proof-side resource instance, never an analyzer component. *)
From Stdlib Require Import List Arith Sorting.Permutation QArith Qminmax Lia Lqa.
From WcetProof Require Import RoundRobinResource RoundRobinFIFO LRArithmetic
 LRService LRSemantics LRIndexedPendingStep LRCompletionEmbedding.
Import ListNotations.
Record rr_machine_clock := RRMachineClock {
 rr_machine_now:nat; rr_machine_last:nat; rr_machine_order:list nat }.
Definition rr_machine_initial order := RRMachineClock 0 0 order.
Definition rr_machine_theta (order:list nat) := rr_qnat(length order-1).
Definition rr_machine_rho (order:list nat) := 1/rr_qnat(length order).
Inductive rr_machine_service units others target : bool -> rr_machine_clock -> rr_machine_clock -> Prop :=
| RRMachineIdle now last order : rr_machine_service units others target false
 (RRMachineClock now last order) (RRMachineClock (S now) last order)
| RRMachineFetch now last order finish next :
 rr_fifo [(now,units)] others last target order=Some([finish],next) ->
 rr_machine_service units others target true (RRMachineClock now last order)
 (RRMachineClock (Nat.max (S now) finish) finish next).
Local Open Scope Q_scope.
Theorem rr_machine_service_total units others target requested state :
 NoDup(rr_machine_order state) -> In target (rr_machine_order state) ->
 exists after,rr_machine_service units others target requested state after.
Proof.
 destruct state as [now last order]; simpl; intros Hnd Hin; destruct requested.
 - destruct (rr_fifo_completion [(now,units)] others last target order (rr_qnat last)
 Hnd Hin (Qle_refl _)) as [finishes [next [Hrun [Hb Hp]]]].
 inversion Hb; subst. match goal with Htail:Forall2 _ _ [] |- _ => inversion Htail; subst end.
 eexists; constructor; exact Hrun.
 - eexists; constructor.
Qed.
Lemma rr_qnat_max a b : rr_qnat(Nat.max a b)==Qmax (rr_qnat a) (rr_qnat b).
Proof.
 destruct (Nat.le_ge_cases a b).
 - rewrite Nat.max_r by assumption; rewrite Q.max_r; [reflexivity|apply rr_qnat_le; assumption].
 - rewrite Nat.max_l by assumption; rewrite Q.max_l; [reflexivity|apply rr_qnat_le; assumption].
Qed.
Theorem rr_machine_service_embeds units others target population requested state after service :
 (0<units)%nat -> NoDup population -> In target population ->
 Permutation population (rr_machine_order state) ->
 lr_service_clock service==rr_qnat(rr_machine_now state) ->
 rr_qnat(rr_machine_last state)<=lr_service_envelope (rr_machine_theta population) (rr_machine_rho population) service ->
 lr_service_work_nonnegative service ->
 rr_machine_service units others target requested state after ->
 exists following,
 lr_service_step (rr_machine_theta population) (rr_machine_rho population)
 (if requested then LRServiceRequest(rr_qnat units) else LRServiceIdle) service following /\
 lr_service_clock following==rr_qnat(rr_machine_now after) /\
 rr_qnat(rr_machine_last after)<=lr_service_envelope (rr_machine_theta population) (rr_machine_rho population) following /\
 lr_service_work_nonnegative following /\ Permutation population (rr_machine_order after).
Proof.
 intros Hu Hnd Hin Hpop Hclock Henvelope Hwork Hstep.
 assert (Hnd0:NoDup(rr_machine_order state)) by (eapply Permutation_NoDup; eauto).
 assert (Hin0:In target (rr_machine_order state)) by (eapply Permutation_in; eauto).
 assert (Hlen:length population=length(rr_machine_order state)) by (apply Permutation_length; exact Hpop).
 assert (Hr:0<rr_machine_rho population).
 { unfold rr_machine_rho. apply Qlt_shift_div_l.
   - unfold rr_qnat. change (inject_Z 0<inject_Z(Z.of_nat(length population))).
     rewrite <-Zlt_Qlt; destruct population; simpl in *; [contradiction|lia].
   - lra. }
 assert (Hamount:0<rr_qnat units).
 { unfold rr_qnat; change (inject_Z 0<inject_Z(Z.of_nat units)); rewrite <-Zlt_Qlt; lia. }
 inversion Hstep; subst; cbn [rr_machine_order rr_machine_now rr_machine_last] in *.
 - exists {|lr_service_clock:=lr_service_clock service+1;lr_service_block:=lr_service_block service|}.
   split; [constructor|]. split.
   + change (lr_service_clock service+1==rr_qnat(S now)). rewrite Hclock. replace (S now) with (now+1)%nat by lia. rewrite rr_qnat_add; reflexivity.
   + split; [exact Henvelope|]; split; assumption.
 - destruct (rr_fifo_completion [(now,units)] others last target order
 (lr_service_envelope (rr_machine_theta population) (rr_machine_rho population) service)
 Hnd0 Hin0 Henvelope) as [finishes [final [Hrun [Hb Hperm]]]].
   match goal with Hrun0:rr_fifo _ _ _ _ _=Some([finish],next) |- _ =>
     rewrite Hrun0 in Hrun; inversion Hrun; subst end.
   inversion Hb; subst.
   assert (Hbound:rr_qnat finish<=lr_finish (rr_machine_theta population) (rr_machine_rho population)
   (lr_service_clock service) (lr_service_envelope (rr_machine_theta population) (rr_machine_rho population) service) (rr_qnat units)).
   { unfold rr_machine_theta,rr_machine_rho,lr_finish in *; rewrite Hlen in *; rewrite Hclock; assumption. }
   set (following:=indexed_request_after (rr_machine_rho population) service (rr_qnat units) (rr_qnat finish)).
   assert (Hs:lr_service_step (rr_machine_theta population) (rr_machine_rho population)
    (LRServiceRequest(rr_qnat units)) service following).
   { apply lr_positive_completion_embeds; assumption. }
   exists following; split; [exact Hs|]; split.
   + change (Qmax (lr_service_clock service+1) (rr_qnat finish)==rr_qnat(Nat.max (S now) finish)).
     rewrite Hclock,rr_qnat_max.
     replace (S now) with (now+1)%nat by lia. rewrite rr_qnat_add; reflexivity.
   + split.
     * unfold following,lr_service_envelope,indexed_request_after; simpl.
       rewrite lr_busy_extend_deadline; exact Hbound.
     * split; [eapply lr_service_step_preserves_work; eauto|].
       eapply Permutation_trans; eauto.
Qed.
Print Assumptions rr_machine_service_total.
Print Assumptions rr_machine_service_embeds.
