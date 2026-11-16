(* SPDX-License-Identifier: BSD-3-Clause
   Remove accumulated calculated time using an explicit external origin.
   Residual zero bounds the actual envelope by that origin, not necessarily
   by the actual clock. No actual request history is erased or equated. *)
From Stdlib Require Import QArith Qminmax Lqa.
From WcetProof Require Import LRArithmetic LRSemantics LRCalculatedTiming.
Local Open Scope Q_scope.
Definition lr_residual_gamma theta rho origin residual service :=
 lr_service_clock service<=origin /\
 lr_service_envelope theta rho service<=origin+residual.
Definition lr_residual_charge theta rho residual event :=
 lr_event_clock theta rho event 0 residual.
Definition lr_residual_next theta rho residual event :=
 Qmax 0 (lr_event_envelope theta rho event 0 residual -
         lr_residual_charge theta rho residual event).

Lemma lr_residual_inclusion theta rho origin small large service :
 small<=large -> lr_residual_gamma theta rho origin small service ->
 lr_residual_gamma theta rho origin large service.
Proof. unfold lr_residual_gamma; intros H [Ha Hv]; split; lra. Qed.

Theorem lr_residual_step_contains theta rho origin residual event before after :
 0<=theta -> 0<rho ->
 lr_residual_gamma theta rho origin residual before ->
 lr_service_step theta rho event before after ->
 lr_residual_gamma theta rho
 (origin+lr_residual_charge theta rho residual event)
 (lr_residual_next theta rho residual event) after.
Proof.
 intros Ht Hr [Ha Hv] Hstep.
 destruct (lr_service_step_observation theta rho event before after origin (origin+residual)
 Ht Hr Hstep Ha Hv) as [Hclock Henv].
 assert (Hc:lr_event_clock theta rho event origin (origin+residual) ==
 lr_residual_charge theta rho residual event+origin).
 { unfold lr_residual_charge; destruct event; simpl; [ring|].
   unfold lr_finish.
   setoid_replace (origin+theta) with ((0+theta)+origin) by ring.
   setoid_replace (origin+residual) with (residual+origin) by ring.
   rewrite lr_qmax_translation.
   setoid_replace (Qmax (0+theta) residual+origin+size/rho) with
    ((Qmax (0+theta) residual+size/rho)+origin) by ring.
   setoid_replace (origin+1) with ((0+1)+origin) by ring.
   apply lr_qmax_translation. }
 assert (He:lr_event_envelope theta rho event origin (origin+residual) ==
 lr_event_envelope theta rho event 0 residual+origin).
 { destruct event; simpl; [ring|]. unfold lr_finish.
   setoid_replace (origin+theta) with ((0+theta)+origin) by ring.
   setoid_replace (origin+residual) with (residual+origin) by ring.
   rewrite lr_qmax_translation; ring. }
 unfold lr_residual_gamma,lr_residual_next.
 pose proof (Q.le_max_r 0 (lr_event_envelope theta rho event 0 residual-
 lr_residual_charge theta rho residual event)).
 split; lra.
Qed.

Theorem lr_residual_request_resets theta rho residual amount :
 lr_residual_next theta rho residual (LRServiceRequest amount) == 0.
Proof.
 unfold lr_residual_next,lr_residual_charge; simpl.
 pose proof (Q.le_max_r (0+1) (lr_finish theta rho 0 residual amount)).
 apply Q.max_l; lra.
Qed.
Theorem lr_residual_idle theta rho residual :
 lr_residual_next theta rho residual LRServiceIdle == Qmax 0 (residual-1).
Proof. reflexivity. Qed.
Theorem lr_residual_zero_stable theta rho event :
 lr_residual_next theta rho 0 event == 0.
Proof.
 destruct event; [unfold lr_residual_next,lr_residual_charge; simpl; apply Q.max_l; lra|
 apply lr_residual_request_resets].
Qed.
Theorem lr_residual_zero_step theta rho origin event before after :
 0<=theta -> 0<rho ->
 lr_residual_gamma theta rho origin 0 before ->
 lr_service_step theta rho event before after ->
 lr_residual_gamma theta rho (origin+lr_residual_charge theta rho 0 event) 0 after.
Proof.
 intros Ht Hr Hg Hstep.
 pose proof (lr_residual_step_contains _ _ _ _ _ _ _ Ht Hr Hg Hstep) as [Ha Hv].
 unfold lr_residual_gamma; rewrite lr_residual_zero_stable in Hv.
 split; assumption.
Qed.
Theorem lr_residual_initial theta rho :
 lr_residual_gamma theta rho 0 0 (lr_service_initial theta).
Proof.
 split; [apply Qle_refl|].
 rewrite (proj2 (lr_service_initial_observation theta rho)); apply Qle_refl.
Qed.
Theorem lr_residual_charge_positive theta rho residual event :
 1<=lr_residual_charge theta rho residual event.
Proof. destruct event; simpl; [apply Qle_refl|apply Q.le_max_l]. Qed.

From Stdlib Require Import List.
Import ListNotations.
Fixpoint lr_zero_charges theta rho events :=
 match events with
 | []=>0
 | event::rest=>lr_residual_charge theta rho 0 event+lr_zero_charges theta rho rest
 end.
Theorem lr_zero_run_contains theta rho events before after :
 0<=theta -> 0<rho -> lr_service_run theta rho events before after ->
 forall origin, lr_residual_gamma theta rho origin 0 before ->
 lr_residual_gamma theta rho (origin+lr_zero_charges theta rho events) 0 after.
Proof.
 intros Ht Hr Hrun; induction Hrun; intros origin Hg.
 - simpl. unfold lr_residual_gamma in *; destruct Hg; split; lra.
 - pose proof (lr_residual_zero_step _ _ _ _ _ _ Ht Hr Hg H) as Hnext.
   specialize (IHHrun _ Hnext). simpl.
   unfold lr_residual_gamma in *; destruct IHHrun; split; lra.
Qed.
Theorem lr_zero_run_elapsed theta rho events before after bound :
 0<=theta -> 0<rho -> lr_service_run theta rho events before after ->
 lr_residual_gamma theta rho (lr_service_clock before) 0 before ->
 lr_zero_charges theta rho events<=bound ->
 lr_service_clock after-lr_service_clock before<=bound.
Proof.
 intros Ht Hr Hrun Hg Hb.
 pose proof (lr_zero_run_contains _ _ _ _ _ Ht Hr Hrun _ Hg) as [Ha Hv]; lra.
Qed.
