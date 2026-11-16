(* SPDX-License-Identifier: BSD-3-Clause
   Calculated clock/envelope charges. These telescope on the calculated run;
   they are NOT bounds on each actual request's response or elapsed round. *)
From Stdlib Require Import List QArith Lqa.
From WcetProof Require Import ServiceTiming LRSemantics.
Import ListNotations.
Local Open Scope Q_scope.
Definition lr_calculated_next (model:Q*Q) (state:Q*Q) event : Q*Q :=
 (lr_event_clock (fst model) (snd model) event (fst state) (snd state),
  lr_event_envelope (fst model) (snd model) event (fst state) (snd state)).
Definition lr_calculated_timing : service_timing (Q*Q) (Q*Q) lr_service_event :=
 {| timing_admitted := fun model => 0 <= fst model /\ 0 < snd model;
    timing_step := fun model before event after => after=lr_calculated_next model before event;
    timing_clock := @fst Q Q;
    timing_charge := fun model before event _ => fst (lr_calculated_next model before event)-fst before |}.
Theorem lr_calculated_timing_laws : service_timing_laws lr_calculated_timing.
Proof. constructor; intros model before event after Had Hstep; change (after=lr_calculated_next model before event) in Hstep; subst after; apply Qle_refl. Qed.
Fixpoint lr_calculated_charges model events state : Q :=
 match events with
 | [] => 0
 | event::rest => fst(lr_calculated_next model state event)-fst state +
    lr_calculated_charges model rest (lr_calculated_next model state event)
 end.
Theorem lr_calculated_trace theta rho events A V :
 service_timed_trace lr_calculated_timing (theta,rho) (A,V)
 (lr_calculated_charges (theta,rho) events (A,V))
 (lr_observation_run theta rho events A V).
Proof.
 revert A V; induction events as [|event rest IH]; intros A V; simpl; [constructor|].
 exact (@ServiceTraceCons (Q*Q) (Q*Q) lr_service_event lr_calculated_timing (theta,rho)
 (A,V) event (lr_calculated_next (theta,rho) (A,V) event)
 (lr_calculated_charges (theta,rho) rest (lr_calculated_next (theta,rho) (A,V) event))
 (lr_observation_run theta rho rest
 (lr_event_clock theta rho event A V) (lr_event_envelope theta rho event A V))
 eq_refl (IH _ _)).
Qed.
Theorem lr_calculated_charge_exact theta rho events A V :
 fst(lr_observation_run theta rho events A V)-A ==
 lr_calculated_charges (theta,rho) events (A,V).
Proof.
 revert A V; induction events as [|event rest IH]; intros A V; simpl; [ring|].
 specialize (IH (lr_event_clock theta rho event A V) (lr_event_envelope theta rho event A V)).
 unfold lr_calculated_next; simpl; lra.
Qed.
Theorem lr_actual_run_calculated_bound theta rho events before after V bound :
 0 <= theta -> 0 < rho ->
 lr_service_run theta rho events before after ->
 lr_service_envelope theta rho before <= V ->
 lr_calculated_charges (theta,rho) events (lr_service_clock before,V) <= bound ->
 lr_service_clock after-lr_service_clock before <= bound.
Proof.
 intros Htheta Hr Hrun Hv Hb.
 destruct (lr_service_run_observation theta rho events before after (lr_service_clock before) V
 Htheta Hr Hrun (Qle_refl _) Hv) as [Ha _].
 pose proof (lr_calculated_charge_exact theta rho events (lr_service_clock before) V); lra.
Qed.
Print Assumptions lr_calculated_timing_laws.
Print Assumptions lr_calculated_trace.
Print Assumptions lr_actual_run_calculated_bound.

From WcetProof Require Import LRArithmetic.
Theorem lr_calculated_clock_translation theta rho event A V delta :
 lr_event_clock theta rho event (A+delta) (V+delta) ==
 lr_event_clock theta rho event A V + delta.
Proof.
 destruct event; simpl; [ring|]. rewrite lr_finish_translation.
 assert (H : A+delta+1 == A+1+delta) by ring. rewrite H.
 apply lr_qmax_translation.
Qed.
Theorem lr_calculated_envelope_translation theta rho event A V delta :
 lr_event_envelope theta rho event (A+delta) (V+delta) ==
 lr_event_envelope theta rho event A V + delta.
Proof. destruct event; simpl; [reflexivity|apply lr_finish_translation]. Qed.
Theorem lr_calculated_charge_translation theta rho event A V delta after :
 timing_charge lr_calculated_timing (theta,rho) (A+delta,V+delta) event after ==
 timing_charge lr_calculated_timing (theta,rho) (A,V) event after.
Proof.
 change (lr_event_clock theta rho event (A+delta) (V+delta)-(A+delta) ==
 lr_event_clock theta rho event A V-A).
 rewrite lr_calculated_clock_translation; ring.
Qed.
Print Assumptions lr_calculated_charge_translation.
