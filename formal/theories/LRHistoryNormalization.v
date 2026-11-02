(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Translation of pending requests and observed departures, including open
   histories. Stable identities and owner service survive a clock-origin
   change. No departure is created and no pending request is completed by
   normalization. These results use the existing completed-packet service. *)
From Stdlib Require Import List Bool Arith QArith Lqa.
From WcetProof Require Import LRService LRCompletion LRPendingEvents LRNormalization.
Import ListNotations.
Local Open Scope Q_scope.

Definition lr_request_shift delta request :=
  LRPendingRequest (lr_pending_id request) (lr_pending_owner request)
    (lr_pending_arrival request+delta) (lr_pending_size request).
Definition lr_departure_shift delta departure :=
  LRDepartureEvent (lr_departure_id departure) (lr_departure_time departure+delta).
Definition lr_trace_shift delta (trace : lr_departure_trace) : lr_departure_trace :=
  fun time => map (lr_departure_shift delta) (trace (time-delta)).

Theorem lr_trace_shift_coherent delta trace :
  lr_departure_prefix_coherent trace -> lr_departure_prefix_coherent (lr_trace_shift delta trace).
Proof.
  intros H earlier later Hle.
  destruct (H (earlier-delta) (later-delta) ltac:(lra)) as [suffix Hsuffix].
  exists (map (lr_departure_shift delta) suffix).
  unfold lr_trace_shift. rewrite Hsuffix,map_app. reflexivity.
Qed.
Theorem lr_trace_shift_extensional delta trace :
  lr_departure_trace_extensional trace -> lr_departure_trace_extensional (lr_trace_shift delta trace).
Proof. intros H first second Heq. unfold lr_trace_shift. rewrite (H (first-delta) (second-delta)) by lra.
  reflexivity. Qed.

Theorem lr_completion_shift delta trace request time :
  lr_event_completed_by (lr_trace_shift delta trace) (lr_request_shift delta request) time <->
  lr_event_completed_by trace request (time-delta).
Proof.
  split; intros [departure [Hin [Hid Htime]]].
  - unfold lr_trace_shift in Hin. apply in_map_iff in Hin as [original [<- Hin]].
    exists original. split; [exact Hin|]. simpl in *. split; [exact Hid|lra].
  - exists (lr_departure_shift delta departure). split.
    + apply in_map; exact Hin.
    + simpl. split; [exact Hid|lra].
Qed.
Theorem lr_completion_shift_bool delta trace request time :
  lr_event_completed (lr_trace_shift delta trace) (lr_request_shift delta request) time =
  lr_event_completed trace request (time-delta).
Proof.
  destruct (lr_event_completed (lr_trace_shift delta trace) (lr_request_shift delta request) time) eqn:Hnew;
    destruct (lr_event_completed trace request (time-delta)) eqn:Hold; auto.
  - apply lr_event_completed_spec,lr_completion_shift,lr_event_completed_spec in Hnew.
    rewrite Hold in Hnew; discriminate.
  - apply lr_event_completed_spec in Hold.
    apply (proj2 (lr_completion_shift delta trace request time)) in Hold.
    apply lr_event_completed_spec in Hold. rewrite Hnew in Hold; discriminate.
Qed.
Theorem lr_completion_shift_at_origin delta trace request time :
  lr_departure_trace_extensional trace ->
  (lr_event_completed_by (lr_trace_shift delta trace) (lr_request_shift delta request) (time+delta) <->
   lr_event_completed_by trace request time).
Proof.
  intro Htrace. rewrite lr_completion_shift. split; intro Hcomplete.
  - exact (lr_event_completion_time_equiv trace request (time+delta-delta) time
      Htrace ltac:(ring) Hcomplete).
  - exact (lr_event_completion_time_equiv trace request time (time+delta-delta)
      Htrace ltac:(ring) Hcomplete).
Qed.

Theorem lr_shift_request_ids delta requests :
  map lr_pending_id (map (lr_request_shift delta) requests) = map lr_pending_id requests.
Proof. rewrite map_map. reflexivity. Qed.
Theorem lr_shift_stable_ids delta requests :
  lr_event_stable_ids (map (lr_request_shift delta) requests) <-> lr_event_stable_ids requests.
Proof. unfold lr_event_stable_ids. rewrite lr_shift_request_ids. reflexivity. Qed.
Theorem lr_shift_positive delta requests :
  lr_event_positive (map (lr_request_shift delta) requests) <-> lr_event_positive requests.
Proof. unfold lr_event_positive. rewrite Forall_map. reflexivity. Qed.
Theorem lr_shift_work delta requests :
  lr_event_work (map (lr_request_shift delta) requests) == lr_event_work requests.
Proof. induction requests; simpl; [reflexivity|rewrite IHrequests; reflexivity]. Qed.
Theorem lr_shift_owner_requests delta requests owner :
  lr_event_owner_requests owner (map (lr_request_shift delta) requests) =
  map (lr_request_shift delta) (lr_event_owner_requests owner requests).
Proof.
  induction requests; [reflexivity|]. unfold lr_event_owner_requests in *; simpl.
  destruct (Nat.eqb (lr_pending_owner a) owner); simpl; now rewrite IHrequests.
Qed.
Theorem lr_shift_served delta requests trace time :
  lr_event_served (map (lr_request_shift delta) requests) (lr_trace_shift delta trace) time ==
  lr_event_served requests trace (time-delta).
Proof.
  induction requests; simpl; [reflexivity|].
  rewrite lr_completion_shift_bool, IHrequests. reflexivity.
Qed.
Theorem lr_shift_owner_service delta requests trace owner time :
  lr_event_owner_service owner (map (lr_request_shift delta) requests) (lr_trace_shift delta trace) time ==
  lr_event_owner_service owner requests trace (time-delta).
Proof. unfold lr_event_owner_service. rewrite lr_shift_owner_requests. apply lr_shift_served. Qed.

Theorem lr_shift_causal delta requests trace :
  lr_event_departures_causal requests trace ->
  lr_event_departures_causal (map (lr_request_shift delta) requests) (lr_trace_shift delta trace).
Proof.
  intros H request Hin time departure Hdeparture Hid.
  apply in_map_iff in Hin as [original [<- Hin]].
  unfold lr_trace_shift in Hdeparture.
  apply in_map_iff in Hdeparture as [oldDeparture [<- Hdeparture]]. simpl in *.
  specialize (H original Hin (time-delta) oldDeparture Hdeparture Hid). lra.
Qed.

Theorem lr_shift_fifo delta requests trace :
  lr_event_fifo requests trace ->
  lr_event_fifo (map (lr_request_shift delta) requests) (lr_trace_shift delta trace).
Proof.
  intros H before request after Hsplit later Hin time Hcompleted.
  destruct (map_eq_app _ _ _ _ Hsplit) as [oldBefore [oldRest [Hrequests [Hbefore Hrest]]]].
  destruct (@map_eq_cons _ _ (lr_request_shift delta) oldRest after request Hrest)
    as [oldRequest [oldAfter [Htail [Hrequest Hafter]]]].
  rewrite Htail in Hrequests.
  rewrite <- Hafter in Hin. apply in_map_iff in Hin as [oldLater [<- Hin]].
  rewrite <- Hrequest, !lr_completion_shift_bool in *.
  exact (H oldBefore oldRequest oldAfter Hrequests oldLater Hin (time-delta) Hcompleted).
Qed.

(* Owner service is preserved pointwise, so pending completion contracts can
   be transported without importing a completed busy-period endpoint. *)
Theorem lr_shift_owner_pending_service theta rho delta block owner requests trace :
  lr_pending_service theta rho block (lr_event_owner_service owner requests trace) ->
  lr_pending_service theta rho (lr_block_shift delta block)
    (lr_event_owner_service owner (map (lr_request_shift delta) requests) (lr_trace_shift delta trace)).
Proof.
  intros H time Hbase Hpending.
  pose proof (lr_pending_service_shift theta rho block
    (lr_event_owner_service owner requests trace) delta H) as Hshift.
  rewrite lr_shift_owner_service in Hpending |- *.
  exact (Hshift time Hbase Hpending).
Qed.

Print Assumptions lr_completion_shift.
Print Assumptions lr_shift_owner_pending_service.
