(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Qminmax Lqa Lists.List Arith Bool.
From WcetProof Require Import LRService LRPendingEvents LRDepartureIdentity.
Import ListNotations.
Local Open Scope Q_scope.

Definition departure_first := LRDepartureEvent 7 1.
Definition departure_replacement := LRDepartureEvent 7 2.
Definition departure_request := LRPendingRequest 7 123 0 1.
Definition departure_once (event : lr_departure_event) : lr_departure_trace :=
  fun time => if Qle_bool (lr_departure_time event) time then [event] else [].

Lemma departure_once_coherent event : lr_departure_prefix_coherent (departure_once event).
Proof.
  intros earlier later Htime. unfold departure_once.
  destruct (Qle_bool (lr_departure_time event) earlier) eqn:Hearly;
    destruct (Qle_bool (lr_departure_time event) later) eqn:Hlate.
  - exists []; reflexivity.
  - apply Qle_bool_iff in Hearly.
    assert (Htrue : Qle_bool (lr_departure_time event) later = true)
      by (apply Qle_bool_iff; lra). congruence.
  - exists [event]; reflexivity.
  - exists []; reflexivity.
Qed.

Lemma departure_once_unique event : lr_departure_ids_unique (departure_once event).
Proof.
  intros time. unfold departure_once.
  destruct (Qle_bool (lr_departure_time event) time); simpl;
    repeat constructor; simpl; tauto.
Qed.

Example departure_first_observed : In departure_first (departure_once departure_first 1).
Proof. vm_compute; auto. Qed.
Example departure_observation_persists : In departure_first (departure_once departure_first 3).
Proof.
  eapply lr_departure_observation_persistent with (earlier := 1).
  - apply departure_once_coherent.
  - compute; discriminate.
  - exact departure_first_observed.
Qed.
Example departure_rational_observations_agree :
  departure_once departure_first 1 = departure_once departure_first (2#2).
Proof.
  apply lr_departure_coherent_extensional; [apply departure_once_coherent|reflexivity].
Qed.
Example departure_identity_unordered_observations first second :
  In first (departure_once departure_first 3) ->
  In second (departure_once departure_first (2#2)) ->
  lr_departure_id first = lr_departure_id second -> first = second.
Proof.
  eapply lr_departure_identity; [apply departure_once_coherent|apply departure_once_unique].
Qed.
Example departure_completion_first : lr_event_completed_by
  (departure_once departure_first) departure_request 1.
Proof. apply lr_event_completed_spec; vm_compute; reflexivity. Qed.
Example departure_completion_equivalent_time : lr_event_completed_by
  (departure_once departure_first) departure_request (2#2).
Proof.
  eapply lr_event_completion_time_equiv with (first := 1).
  - apply lr_departure_coherent_extensional, departure_once_coherent.
  - reflexivity.
  - exact departure_completion_first.
Qed.
Example departure_chosen_time_bounds_earlier_completion :
  lr_departure_time departure_first <= 1.
Proof.
  eapply lr_departure_completed_by_chosen_time with
    (trace := departure_once departure_first) (request := departure_request) (observation := 3).
  - apply departure_once_coherent.
  - apply departure_once_unique.
  - exact departure_observation_persists.
  - reflexivity.
  - exact departure_completion_first.
Qed.
Definition departure_service time := if Qle_bool 1 time then 1 else 0.
Lemma departure_service_supplies_event time :
  1 <= departure_service time ->
  lr_event_completed_by (departure_once departure_first) departure_request time.
Proof.
  unfold departure_service. destruct (Qle_bool 1 time) eqn:Htime; [|intros; lra].
  intros _. exists departure_first. split.
  - unfold departure_once,departure_first; simpl. rewrite Htime; simpl; auto.
  - split; [reflexivity|apply Qle_bool_iff; assumption].
Qed.
Example departure_service_has_existing_finish :
  lr_completion_semantics 1 departure_service (lr_departure_time departure_first).
Proof.
  eapply lr_departure_chosen_completion_semantics with
    (trace := departure_once departure_first) (request := departure_request) (observation := 1).
  - apply departure_once_coherent.
  - apply departure_once_unique.
  - exact departure_first_observed.
  - reflexivity.
  - apply departure_service_supplies_event.
Qed.

Definition departure_duplicates : lr_departure_trace := fun _ => [departure_first;departure_replacement].
Example departure_duplicates_coherent : lr_departure_prefix_coherent departure_duplicates.
Proof. intros earlier later H; exists []; reflexivity. Qed.
Example departure_duplicate_ids_rejected : ~ lr_departure_ids_unique departure_duplicates.
Proof.
  intros H. specialize (H 0). unfold departure_duplicates in H; simpl in H.
  inversion H; subst. contradiction H2; simpl; auto.
Qed.
Example departure_duplicate_events_differ : departure_first <> departure_replacement.
Proof. discriminate. Qed.
Example departure_duplicates_do_not_justify_chosen_finish :
  lr_event_completed_by departure_duplicates departure_request 1 /\
  In departure_replacement (departure_duplicates 2) /\
  ~ (lr_departure_time departure_replacement <= 1).
Proof.
  split; [apply lr_event_completed_spec; vm_compute; reflexivity|].
  split; [simpl; auto|simpl; lra].
Qed.

Definition departure_incoherent : lr_departure_trace :=
  fun time => if Qle_bool time 1 then [departure_first] else [departure_replacement].
Example departure_incoherent_unique : lr_departure_ids_unique departure_incoherent.
Proof.
  intros time. unfold departure_incoherent. destruct (Qle_bool time 1); simpl;
    repeat constructor; simpl; tauto.
Qed.
Example departure_missing_coherence_counterexample :
  ~ lr_departure_prefix_coherent departure_incoherent.
Proof.
  intros Hcoherent.
  assert (Hidentity : departure_first = departure_replacement).
  { eapply lr_departure_identity with (trace := departure_incoherent) (firstTime := 1) (secondTime := 2).
    - exact Hcoherent.
    - exact departure_incoherent_unique.
    - vm_compute; auto.
    - vm_compute; auto.
    - reflexivity. }
  discriminate.
Qed.
Example departure_incoherence_does_not_justify_chosen_finish :
  lr_event_completed_by departure_incoherent departure_request 1 /\
  In departure_replacement (departure_incoherent 2) /\
  ~ (lr_departure_time departure_replacement <= 1).
Proof.
  split; [apply lr_event_completed_spec; vm_compute; reflexivity|].
  split; [vm_compute; auto|simpl; lra].
Qed.
Example departure_empty_observation_supplies_no_finish :
  ~ lr_event_completed_by (fun _ => []) departure_request 1.
Proof. intros [event [Hin _]]; contradiction. Qed.
Example departure_known_future_event_is_not_completion :
  ~ lr_event_completed_by (fun _ => [departure_first]) departure_request 0.
Proof.
  intros H. apply lr_event_completed_spec in H. vm_compute in H; discriminate.
Qed.
