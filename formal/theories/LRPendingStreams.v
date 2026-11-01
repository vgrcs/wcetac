(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.

   LR completion over extensible arrival and departure observations.  There
   is no finite global request catalogue: every rational time supplies its
   own finite actual arrival prefix, which may grow without bound.  Request
   records have no finish field.  Owner annotations are recomputed from the
   arrival-only partition and are proved stable when observations extend.

   Owner service at t counts completed packets in the arrival prefix AT t.
   A common finite observation at max(t, selected arrival) suffices to prove
   prefix completion.  FIFO makes later owner departures irrelevant while
   the selected request is pending; no hypothetical finishing time, complete
   future busy period, or complete global catalogue is assumed.

   Prefix coherence, positive sizes, FIFO and causal departures are explicit
   trace-admission properties.  The pending LR service guarantee remains a
   model premise; its paper maximal-period and machine adapters are separate. *)
From Stdlib Require Import QArith Qminmax Lqa Lia Lists.List Bool Arith.
From WcetProof Require Import LRService LRCompletion LRPendingEvents LRPendingOwnership.
Import ListNotations.
Local Open Scope Q_scope.

Definition lr_arrival_trace := Q -> list lr_pending_request.
Definition lr_arrival_prefix_coherent (arrivals : lr_arrival_trace) :=
  forall earlier later, earlier <= later ->
    exists suffix, arrivals later = arrivals earlier ++ suffix.
Definition lr_stream_positive (arrivals : lr_arrival_trace) :=
  forall time, lr_event_positive (arrivals time).
Definition lr_stream_stable_ids (arrivals : lr_arrival_trace) :=
  forall time, lr_event_stable_ids (arrivals time).

Definition lr_stream_catalogue rho (arrivals : lr_arrival_trace) time :=
  lr_pending_catalogue rho (arrivals time).
Definition lr_stream_service rho arrivals (departures : lr_departure_trace) owner time :=
  lr_event_owner_service owner (lr_stream_catalogue rho arrivals time) departures time.
Definition lr_stream_fifo rho arrivals departures :=
  forall horizon owner,
    lr_event_fifo (lr_event_owner_requests owner (lr_stream_catalogue rho arrivals horizon)) departures.
Definition lr_stream_departures_causal (arrivals : lr_arrival_trace) departures :=
  forall horizon, lr_event_departures_causal (arrivals horizon) departures.
Definition lr_stream_arrivals_past (arrivals : lr_arrival_trace) :=
  forall time request, In request (arrivals time) -> lr_pending_arrival request <= time.
Definition lr_stream_arrivals_visible (arrivals : lr_arrival_trace) :=
  forall horizon request, In request (arrivals horizon) -> forall time,
    lr_pending_arrival request <= time -> In request (arrivals time).

Definition lr_stream_selection (arrivals : lr_arrival_trace) before request :=
  exists after, arrivals (lr_pending_arrival request) = before ++ request :: after.
Definition lr_stream_selected_state rho before :=
  lr_pending_partition_fold rho before lr_pending_partition_empty.
Definition lr_stream_selected_owner rho before request :=
  lr_pending_step_owner rho (lr_stream_selected_state rho before) request.
Definition lr_stream_selected_request rho before request :=
  lr_pending_assign_owner (lr_stream_selected_owner rho before request) request.
Definition lr_stream_owner_before rho before request :=
  lr_event_owner_requests (lr_stream_selected_owner rho before request)
    (lr_pending_catalogue rho before).
Definition lr_stream_selected_block rho before request : lr_busy_block :=
  {| lr_busy_base := lr_busy_base
       (lr_pending_step_block rho (lr_stream_selected_state rho before) request);
     lr_busy_work := lr_event_work
       (lr_stream_owner_before rho before request ++ [lr_stream_selected_request rho before request]) |}.

Theorem lr_stream_catalogue_extension rho arrivals earlier later :
  lr_arrival_prefix_coherent arrivals -> earlier <= later ->
  exists suffix, lr_stream_catalogue rho arrivals later =
    lr_stream_catalogue rho arrivals earlier ++ suffix.
Proof.
  intros Hcoherent Htime. destruct (Hcoherent earlier later Htime) as [suffix Hsuffix].
  unfold lr_stream_catalogue. rewrite Hsuffix. apply lr_pending_catalogue_extension.
Qed.

Theorem lr_stream_catalogue_stable_ids rho arrivals time :
  lr_stream_stable_ids arrivals -> lr_event_stable_ids (lr_stream_catalogue rho arrivals time).
Proof. intros Hids. apply lr_pending_catalogue_stable_ids, Hids. Qed.

Theorem lr_stream_request_identity arrivals earlier later first second :
  lr_arrival_prefix_coherent arrivals -> lr_stream_stable_ids arrivals ->
  earlier <= later -> In first (arrivals earlier) -> In second (arrivals later) ->
  lr_pending_id first = lr_pending_id second -> first = second.
Proof.
  intros Hcoherent Hids Htime Hfirst Hsecond Hid.
  eapply lr_event_stable_identity; [apply Hids| |exact Hsecond|exact Hid].
  destruct (Hcoherent earlier later Htime) as [suffix Hsuffix].
  rewrite Hsuffix. apply in_or_app; left; exact Hfirst.
Qed.

Theorem lr_stream_annotated_identity rho arrivals earlier later first second :
  lr_arrival_prefix_coherent arrivals -> lr_stream_stable_ids arrivals ->
  earlier <= later ->
  In first (lr_stream_catalogue rho arrivals earlier) ->
  In second (lr_stream_catalogue rho arrivals later) ->
  lr_pending_id first = lr_pending_id second -> first = second.
Proof.
  intros Hcoherent Hids Htime Hfirst Hsecond Hid.
  eapply lr_event_stable_identity; [apply lr_stream_catalogue_stable_ids, Hids| |exact Hsecond|exact Hid].
  destruct (lr_stream_catalogue_extension rho arrivals earlier later Hcoherent Htime)
    as [suffix Hsuffix].
  rewrite Hsuffix. apply in_or_app; left; exact Hfirst.
Qed.

Lemma lr_stream_catalogue_positive rho arrivals time :
  lr_stream_positive arrivals -> lr_event_positive (lr_stream_catalogue rho arrivals time).
Proof. intros Hpositive. apply lr_pending_annotation_positive, Hpositive. Qed.

Lemma lr_event_owner_positive owner requests :
  lr_event_positive requests -> lr_event_positive (lr_event_owner_requests owner requests).
Proof.
  unfold lr_event_positive. intros Hpositive. apply Forall_forall.
  intros request Hin. apply Forall_forall with (x := request) in Hpositive; [exact Hpositive|].
  exact (proj1 (lr_event_owner_member owner requests request Hin)).
Qed.

Lemma lr_event_owner_service_app owner before after departures time :
  lr_event_owner_service owner (before ++ after) departures time ==
    lr_event_owner_service owner before departures time +
    lr_event_owner_service owner after departures time.
Proof.
  unfold lr_event_owner_service, lr_event_owner_requests.
  rewrite filter_app. apply lr_event_served_app.
Qed.

Lemma lr_event_owner_service_prefix owner before after departures time :
  lr_event_positive after ->
  lr_event_owner_service owner before departures time <=
    lr_event_owner_service owner (before ++ after) departures time.
Proof.
  intros Hpositive. rewrite lr_event_owner_service_app.
  pose proof (lr_event_served_nonnegative (lr_event_owner_requests owner after) departures time
    (lr_event_owner_positive owner after Hpositive)).
  unfold lr_event_owner_service; lra.
Qed.

Theorem lr_stream_service_nonnegative rho arrivals departures owner time :
  lr_stream_positive arrivals -> 0 <= lr_stream_service rho arrivals departures owner time.
Proof.
  intros Hpositive. apply lr_event_served_nonnegative.
  apply lr_pending_catalogue_owner_positive, Hpositive.
Qed.

Theorem lr_stream_service_monotone rho arrivals departures owner earlier later :
  lr_arrival_prefix_coherent arrivals -> lr_departure_prefix_coherent departures ->
  lr_stream_positive arrivals -> earlier <= later ->
  lr_stream_service rho arrivals departures owner earlier <=
    lr_stream_service rho arrivals departures owner later.
Proof.
  intros Harrivals Hdepartures Hpositive Htime.
  destruct (lr_stream_catalogue_extension rho arrivals earlier later Harrivals Htime)
    as [suffix Hsuffix].
  unfold lr_stream_service. eapply Qle_trans with
    (y := lr_event_owner_service owner (lr_stream_catalogue rho arrivals earlier) departures later).
  - apply lr_event_served_monotone; [|exact Hdepartures|exact Htime].
    apply lr_pending_catalogue_owner_positive, Hpositive.
  - rewrite Hsuffix. apply lr_event_owner_service_prefix.
    pose proof (lr_stream_catalogue_positive rho arrivals later Hpositive) as Hcatalogue.
    unfold lr_event_positive in *. rewrite Hsuffix, Forall_app in Hcatalogue. tauto.
Qed.

Theorem lr_stream_service_rational_equivalence rho arrivals departures owner first second :
  lr_arrival_prefix_coherent arrivals -> lr_departure_prefix_coherent departures ->
  lr_stream_positive arrivals -> first == second ->
  lr_stream_service rho arrivals departures owner first ==
    lr_stream_service rho arrivals departures owner second.
Proof.
  intros Harrivals Hdepartures Hpositive Heq. apply Qle_antisym;
    apply lr_stream_service_monotone; try assumption; lra.
Qed.

Lemma lr_stream_catalogue_origin rho arrivals horizon annotated :
  In annotated (lr_stream_catalogue rho arrivals horizon) ->
  exists request, In request (arrivals horizon) /\ lr_pending_id request = lr_pending_id annotated.
Proof.
  intros Hin.
  assert (Hid : In (lr_pending_id annotated)
    (map lr_pending_id (lr_stream_catalogue rho arrivals horizon))) by (apply in_map; exact Hin).
  unfold lr_stream_catalogue, lr_pending_catalogue in Hid.
  rewrite lr_pending_annotation_ids in Hid. apply in_map_iff in Hid.
  destruct Hid as [request [Hid Hpresent]]. exists request; auto.
Qed.

Lemma lr_stream_catalogue_id_present rho arrivals horizon request :
  In request (arrivals horizon) ->
  exists annotated, In annotated (lr_stream_catalogue rho arrivals horizon) /\
    lr_pending_id annotated = lr_pending_id request.
Proof.
  intros Hin.
  assert (Hid : In (lr_pending_id request) (map lr_pending_id (arrivals horizon)))
    by (apply in_map; exact Hin).
  rewrite <- (lr_pending_annotation_ids rho (arrivals horizon) lr_pending_partition_empty) in Hid.
  apply in_map_iff in Hid. destruct Hid as [annotated [Hid Hpresent]]. exists annotated; auto.
Qed.

Theorem lr_stream_completed_request_visible rho arrivals departures horizon time request :
  lr_stream_arrivals_visible arrivals -> lr_stream_departures_causal arrivals departures ->
  In request (lr_stream_catalogue rho arrivals horizon) ->
  lr_event_completed departures request time = true ->
  exists earlier, In earlier (lr_stream_catalogue rho arrivals time) /\
    lr_pending_id earlier = lr_pending_id request.
Proof.
  intros Hvisible Hcausal Hin Hcompleted.
  destruct (lr_stream_catalogue_origin rho arrivals horizon request Hin) as [original [Horiginal Hid]].
  apply lr_event_completed_spec in Hcompleted as [departure [Hdeparture [HdepartureId Htime]]].
  assert (Harrival : lr_pending_arrival original <= time).
  { pose proof (Hcausal horizon original Horiginal time departure Hdeparture ltac:(congruence)). lra. }
  destruct (lr_stream_catalogue_id_present rho arrivals time original
    (Hvisible horizon original Horiginal time Harrival)) as [earlier [Hearlier HearlierId]].
  exists earlier; split; [exact Hearlier|congruence].
Qed.

Lemma lr_stream_nodup_disjoint {A : Type} (before after : list A) element :
  NoDup (before ++ after) -> In element before -> ~ In element after.
Proof.
  induction before as [|first rest IH]; simpl; intros Hnodup Hin Hafter; [contradiction|].
  inversion Hnodup as [|? ? Hfresh Hrest]; subst.
  destruct Hin as [<-|Hin].
  - apply Hfresh. apply in_or_app; right; exact Hafter.
  - eapply IH; eauto.
Qed.

(* Any larger observation gives EXACTLY the same service at the earlier
   time.  Causality and arrival visibility exclude a completed packet that
   would first become known only in the later arrival prefix. *)
Theorem lr_stream_service_larger_observation rho arrivals departures owner time horizon :
  lr_arrival_prefix_coherent arrivals -> lr_stream_stable_ids arrivals ->
  lr_stream_arrivals_visible arrivals -> lr_stream_departures_causal arrivals departures ->
  time <= horizon ->
  lr_event_owner_service owner (lr_stream_catalogue rho arrivals horizon) departures time ==
    lr_stream_service rho arrivals departures owner time.
Proof.
  intros Hcoherent Hids Hvisible Hcausal Htime.
  destruct (lr_stream_catalogue_extension rho arrivals time horizon Hcoherent Htime)
    as [suffix Hsuffix].
  pose proof (lr_stream_catalogue_stable_ids rho arrivals horizon Hids) as Hstable.
  unfold lr_event_stable_ids in Hstable. rewrite Hsuffix, map_app in Hstable.
  rewrite Hsuffix, lr_event_owner_service_app.
  assert (Hzero : lr_event_owner_service owner suffix departures time == 0).
  { apply lr_event_no_completion_no_service. intros request Hin.
    destruct (lr_event_owner_member owner suffix request Hin) as [HsuffixMember Howner].
    destruct (lr_event_completed departures request time) eqn:Hcompleted; [|reflexivity].
    assert (Hwhole : In request (lr_stream_catalogue rho arrivals horizon)).
    { rewrite Hsuffix. apply in_or_app; right; exact HsuffixMember. }
    destruct (lr_stream_completed_request_visible rho arrivals departures horizon time request
      Hvisible Hcausal Hwhole Hcompleted) as [earlier [Hearlier HearlierId]].
    exfalso. eapply (lr_stream_nodup_disjoint _ _ (lr_pending_id request) Hstable).
    - rewrite <- HearlierId. apply in_map; exact Hearlier.
    - apply in_map; exact HsuffixMember. }
  rewrite Hzero. unfold lr_stream_service; ring.
Qed.

Theorem lr_stream_selected_later_prefix arrivals before request horizon :
  lr_arrival_prefix_coherent arrivals -> lr_stream_selection arrivals before request ->
  lr_pending_arrival request <= horizon ->
  exists after, arrivals horizon = before ++ request :: after.
Proof.
  intros Hcoherent [initialAfter Hselected] Htime.
  destruct (Hcoherent (lr_pending_arrival request) horizon Htime) as [later Hlater].
  exists (initialAfter ++ later). rewrite Hlater, Hselected, <- app_assoc. reflexivity.
Qed.

Lemma lr_pending_catalogue_selected_split rho before request after :
  exists later,
    lr_pending_catalogue rho (before ++ request :: after) =
    lr_pending_catalogue rho before ++ lr_stream_selected_request rho before request :: later.
Proof.
  unfold lr_pending_catalogue. rewrite lr_pending_annotate_app; simpl.
  eexists; reflexivity.
Qed.

Lemma lr_stream_owner_catalogue_split rho before request after :
  exists later,
    lr_event_owner_requests (lr_stream_selected_owner rho before request)
      (lr_pending_catalogue rho (before ++ request :: after)) =
    lr_stream_owner_before rho before request ++ lr_stream_selected_request rho before request :: later.
Proof.
  destruct (lr_pending_catalogue_selected_split rho before request after) as [later Hlater].
  rewrite Hlater. unfold lr_event_owner_requests, lr_stream_owner_before.
  rewrite filter_app; simpl.
  unfold lr_stream_selected_request, lr_pending_assign_owner; simpl.
  rewrite Nat.eqb_refl. eexists; reflexivity.
Qed.

Theorem lr_stream_selection_positive rho arrivals before request :
  lr_stream_positive arrivals -> lr_stream_selection arrivals before request ->
  lr_event_positive
    (lr_stream_owner_before rho before request ++ [lr_stream_selected_request rho before request]).
Proof.
  intros Hpositive [after Hselection].
  pose proof (lr_pending_catalogue_owner_positive rho _
    (lr_stream_selected_owner rho before request) (Hpositive (lr_pending_arrival request))) as Howner.
  rewrite Hselection in Howner.
  destruct (lr_stream_owner_catalogue_split rho before request after) as [later Hsplit].
  rewrite Hsplit in Howner. unfold lr_event_positive in *.
  apply Forall_app in Howner as [Hbefore Htail]. apply Forall_app.
  split; [exact Hbefore|]. inversion Htail; subst; constructor; auto.
Qed.

(* The entire suffix, of any length, contributes zero owner service while
   the selected request is pending.  This does not require the owning busy
   period to have ended or the later requests to have finishing times. *)
Theorem lr_stream_pending_future_irrelevant rho before request after departures time :
  lr_event_fifo
    (lr_event_owner_requests (lr_stream_selected_owner rho before request)
      (lr_pending_catalogue rho (before ++ request :: after))) departures ->
  lr_event_completed departures request time = false ->
  lr_event_owner_service (lr_stream_selected_owner rho before request)
    (lr_pending_catalogue rho (before ++ request :: after)) departures time ==
  lr_event_owner_service (lr_stream_selected_owner rho before request)
    (lr_pending_catalogue rho before) departures time.
Proof.
  intros Hfifo Hpending.
  destruct (lr_stream_owner_catalogue_split rho before request after) as [later Hsplit].
  unfold lr_event_owner_service. rewrite Hsplit, lr_event_served_app.
  rewrite Hsplit in Hfifo.
  pose proof (lr_event_fifo_pending_suffix
    (lr_stream_owner_before rho before request) (lr_stream_selected_request rho before request)
    later departures time Hfifo Hpending) as Hzero.
  rewrite Hzero. unfold lr_stream_owner_before. ring.
Qed.

(* Work is compared with service of the actual observation at [time].  The
   larger common observation is used only in the proof, to expose the same
   selected owner prefix in a finite catalogue. *)
Theorem lr_stream_prefix_work_completion rho arrivals departures before request time :
  lr_arrival_prefix_coherent arrivals -> lr_stream_positive arrivals ->
  lr_stream_fifo rho arrivals departures -> lr_stream_selection arrivals before request ->
  lr_busy_work (lr_stream_selected_block rho before request) <=
    lr_stream_service rho arrivals departures (lr_stream_selected_owner rho before request) time ->
  lr_event_completed_by departures request time.
Proof.
  intros Hcoherent Hpositive Hfifo Hselection Hwork.
  set (horizon := Qmax (lr_pending_arrival request) time).
  assert (Harrival : lr_pending_arrival request <= horizon) by (apply Q.le_max_l).
  assert (Htime : time <= horizon) by (apply Q.le_max_r).
  destruct (lr_stream_selected_later_prefix arrivals before request horizon Hcoherent Hselection Harrival)
    as [after Harrivals].
  destruct (lr_stream_owner_catalogue_split rho before request after) as [later Hsplit].
  assert (HpositiveWhole : lr_event_positive
    (lr_event_owner_requests (lr_stream_selected_owner rho before request)
      (lr_stream_catalogue rho arrivals horizon))).
  { apply lr_pending_catalogue_owner_positive, Hpositive. }
  pose proof (Hfifo horizon (lr_stream_selected_owner rho before request)) as HfifoWhole.
  assert (Hservice : lr_stream_service rho arrivals departures
      (lr_stream_selected_owner rho before request) time <=
    lr_event_owner_service (lr_stream_selected_owner rho before request)
      (lr_stream_catalogue rho arrivals horizon) departures time).
  { destruct (lr_stream_catalogue_extension rho arrivals time horizon Hcoherent Htime)
      as [suffix Hsuffix].
    unfold lr_stream_service. rewrite Hsuffix. apply lr_event_owner_service_prefix.
    pose proof (lr_stream_catalogue_positive rho arrivals horizon Hpositive) as Hp.
    unfold lr_event_positive in *. rewrite Hsuffix, Forall_app in Hp. tauto. }
  unfold lr_stream_catalogue in HpositiveWhole, HfifoWhole, Hservice.
  rewrite Harrivals in HpositiveWhole, HfifoWhole, Hservice.
  assert (Hcomplete : lr_event_completed_by departures
    (lr_stream_selected_request rho before request) time).
  { eapply lr_event_owner_prefix_completion; [exact Hsplit|exact HpositiveWhole|exact HfifoWhole|].
    eapply Qle_trans; [exact Hwork|exact Hservice]. }
  exact Hcomplete.
Qed.

Theorem lr_stream_pending_deadline_completion theta rho arrivals departures before request :
  0 <= theta -> 0 < rho ->
  lr_arrival_prefix_coherent arrivals -> lr_stream_positive arrivals ->
  lr_stream_fifo rho arrivals departures -> lr_stream_selection arrivals before request ->
  lr_pending_service theta rho (lr_stream_selected_block rho before request)
    (lr_stream_service rho arrivals departures (lr_stream_selected_owner rho before request)) ->
  lr_event_completed_by departures request
    (lr_busy_deadline theta rho (lr_stream_selected_block rho before request)).
Proof.
  intros Htheta Hrate Hcoherent Hpositive Hfifo Hselection Hservice.
  eapply lr_stream_prefix_work_completion with (rho := rho) (arrivals := arrivals) (before := before);
    try assumption.
  apply lr_pending_service_reaches_work; try assumption.
  apply lr_event_work_nonnegative. eapply lr_stream_selection_positive; eauto.
Qed.

Theorem lr_stream_pending_departure_witness theta rho arrivals departures before request :
  0 <= theta -> 0 < rho ->
  lr_arrival_prefix_coherent arrivals -> lr_stream_positive arrivals ->
  lr_stream_fifo rho arrivals departures -> lr_stream_selection arrivals before request ->
  lr_stream_departures_causal arrivals departures ->
  lr_pending_service theta rho (lr_stream_selected_block rho before request)
    (lr_stream_service rho arrivals departures (lr_stream_selected_owner rho before request)) ->
  exists departure,
    In departure (departures (lr_busy_deadline theta rho (lr_stream_selected_block rho before request))) /\
    lr_departure_id departure = lr_pending_id request /\
    lr_pending_arrival request <= lr_departure_time departure /\
    lr_departure_time departure <= lr_busy_deadline theta rho (lr_stream_selected_block rho before request).
Proof.
  intros Htheta Hrate Hcoherent Hpositive Hfifo Hselection Hcausal Hservice.
  destruct (lr_stream_pending_deadline_completion theta rho arrivals departures before request
    Htheta Hrate Hcoherent Hpositive Hfifo Hselection Hservice) as [departure [Hin [Hid Htime]]].
  exists departure. repeat split; try assumption.
  eapply (Hcausal (lr_pending_arrival request)); [|exact Hin|exact Hid].
  destruct Hselection as [after Hselection]. rewrite Hselection.
  apply in_or_app; right; simpl; auto.
Qed.

Print Assumptions lr_stream_catalogue_extension.
Print Assumptions lr_stream_request_identity.
Print Assumptions lr_stream_service_monotone.
Print Assumptions lr_stream_service_larger_observation.
Print Assumptions lr_stream_pending_future_irrelevant.
Print Assumptions lr_stream_prefix_work_completion.
Print Assumptions lr_stream_pending_deadline_completion.
Print Assumptions lr_stream_pending_departure_witness.
