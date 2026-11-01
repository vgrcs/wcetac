(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.

   Identity of actual departure events across finite trace observations.
   Prefix coherence and unique departure IDs in each observation imply one
   immutable event per ID, even when the two observations are unordered.
   A previously derived departure witness can therefore supply the finish
   used by completion semantics. No least rational time, choice of a future
   finish, final busy-period completion, or service bound is assumed here.

   This is a trace-admission adapter. Establishing these event properties
   from machine execution remains separate. Rational observation equality
   is handled by Qeq; immutable event identity is structural equality. *)
From Stdlib Require Import QArith Qminmax Lqa Lists.List Arith.
From WcetProof Require Import LRService LRPendingEvents.
Import ListNotations.
Local Open Scope Q_scope.

Definition lr_departure_ids_unique (trace : lr_departure_trace) :=
  forall time, NoDup (map lr_departure_id (trace time)).

Lemma lr_departure_list_identity departures first second :
  NoDup (map lr_departure_id departures) ->
  In first departures -> In second departures ->
  lr_departure_id first = lr_departure_id second -> first = second.
Proof.
  induction departures as [|departure rest IH]; simpl;
    intros Hids Hfirst Hsecond Hid; [contradiction|].
  inversion Hids as [|id ids Hfresh Hrest]; subst.
  destruct Hfirst as [<-|Hfirst]; destruct Hsecond as [<-|Hsecond]; auto.
  - exfalso. apply Hfresh. rewrite Hid. apply in_map; exact Hsecond.
  - exfalso. apply Hfresh. rewrite <- Hid. apply in_map; exact Hfirst.
Qed.

Theorem lr_departure_observation_persistent trace earlier later departure :
  lr_departure_prefix_coherent trace -> earlier <= later ->
  In departure (trace earlier) -> In departure (trace later).
Proof.
  intros Hcoherent Htime Hin.
  destruct (Hcoherent earlier later Htime) as [suffix Hsuffix].
  rewrite Hsuffix. apply in_or_app; left; assumption.
Qed.

Theorem lr_departure_identity trace firstTime secondTime first second :
  lr_departure_prefix_coherent trace -> lr_departure_ids_unique trace ->
  In first (trace firstTime) -> In second (trace secondTime) ->
  lr_departure_id first = lr_departure_id second -> first = second.
Proof.
  intros Hcoherent Hunique Hfirst Hsecond Hid.
  eapply lr_departure_list_identity with (departures := trace (Qmax firstTime secondTime)).
  - apply Hunique.
  - eapply lr_departure_observation_persistent; [exact Hcoherent|apply Q.le_max_l|exact Hfirst].
  - eapply lr_departure_observation_persistent; [exact Hcoherent|apply Q.le_max_r|exact Hsecond].
  - exact Hid.
Qed.

Theorem lr_departure_completed_by_chosen_time trace request observation chosen time :
  lr_departure_prefix_coherent trace -> lr_departure_ids_unique trace ->
  In chosen (trace observation) -> lr_departure_id chosen = lr_pending_id request ->
  lr_event_completed_by trace request time -> lr_departure_time chosen <= time.
Proof.
  intros Hcoherent Hunique Hchosen HchosenId [departure [Hin [Hid Htime]]].
  assert (Hequal : chosen = departure).
  { eapply lr_departure_identity; eauto. congruence. }
  now rewrite Hequal.
Qed.

Theorem lr_departure_chosen_completion_semantics trace request observation chosen work served :
  lr_departure_prefix_coherent trace -> lr_departure_ids_unique trace ->
  In chosen (trace observation) -> lr_departure_id chosen = lr_pending_id request ->
  (forall time, work <= served time -> lr_event_completed_by trace request time) ->
  lr_completion_semantics work served (lr_departure_time chosen).
Proof.
  intros Hcoherent Hunique Hchosen Hid Hcomplete time Hwork.
  eapply lr_departure_completed_by_chosen_time; eauto.
Qed.

Theorem lr_departure_completion_witnesses_agree trace request firstTime secondTime
    first second :
  lr_departure_prefix_coherent trace -> lr_departure_ids_unique trace ->
  In first (trace firstTime) -> lr_departure_id first = lr_pending_id request ->
  In second (trace secondTime) -> lr_departure_id second = lr_pending_id request ->
  first = second /\ lr_departure_time first == lr_departure_time second.
Proof.
  intros Hcoherent Hunique Hfirst HfirstId Hsecond HsecondId.
  assert (Hequal : first = second) by (eapply lr_departure_identity; eauto; congruence).
  split; [exact Hequal|rewrite Hequal; reflexivity].
Qed.

Print Assumptions lr_departure_identity.
Print Assumptions lr_departure_completed_by_chosen_time.
Print Assumptions lr_departure_chosen_completion_semantics.
