(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.

   Arrival observations computed from the proof history of one blocking
   pending phase.  The round constructs each request's arrival from its actual
   clock.  Observations retain the leading requests whose arrivals have passed;
   no caller-supplied compatible schedule or authoritative owner is needed.
   The finite history is the issued prefix at this phase, not a finite global
   catalogue for a continuing execution. Future issue waits for resume. *)
From Stdlib Require Import List QArith Lqa Arith Lia.
From WcetProof Require Import LRService LRSemantics LRPendingEvents LRPendingOwnership
  LRPendingStreams LRPendingWork LRRoundHistory.
Import ListNotations.
Local Open Scope Q_scope.

Fixpoint machine_request_observation (history : list lr_pending_request) (time : Q) :=
  match history with
  | [] => []
  | request :: rest =>
      if Qle_bool (lr_pending_arrival request) time
      then request :: machine_request_observation rest time
      else []
  end.

Theorem machine_request_observation_prefix history time :
  exists suffix, history = machine_request_observation history time ++ suffix.
Proof.
  induction history as [|request rest IH]; simpl; [exists []; reflexivity|].
  destruct (Qle_bool (lr_pending_arrival request) time).
  - destruct IH as [suffix Hsuffix]. exists suffix. simpl; now rewrite <- Hsuffix.
  - exists (request :: rest); reflexivity.
Qed.

Theorem machine_request_observation_coherent history :
  lr_arrival_prefix_coherent (machine_request_observation history).
Proof.
  intros earlier later Htime. induction history as [|request rest IH]; simpl.
  - exists []; reflexivity.
  - destruct (Qle_bool (lr_pending_arrival request) earlier) eqn:Hearly,
      (Qle_bool (lr_pending_arrival request) later) eqn:Hlate.
    + destruct IH as [suffix Hsuffix]. exists suffix; simpl; now rewrite Hsuffix.
    + apply Qle_bool_iff in Hearly.
      assert (Htrue : Qle_bool (lr_pending_arrival request) later = true)
        by (apply Qle_bool_iff; lra). congruence.
    + exists (request :: machine_request_observation rest later); reflexivity.
    + exists []; reflexivity.
Qed.

Theorem machine_request_observation_positive history :
  lr_event_positive history -> lr_stream_positive (machine_request_observation history).
Proof.
  intros Hpositive time. induction Hpositive as [|request rest Hrequest Hrest IH]; simpl.
  - constructor.
  - destruct (Qle_bool (lr_pending_arrival request) time); constructor; assumption.
Qed.

Theorem machine_request_observation_stable_ids history :
  lr_event_stable_ids history -> lr_stream_stable_ids (machine_request_observation history).
Proof.
  intros Hids time. destruct (machine_request_observation_prefix history time) as [suffix Hsuffix].
  rewrite Hsuffix in Hids. eapply lr_pending_stable_prefix; exact Hids.
Qed.

Theorem machine_request_observation_past history :
  lr_stream_arrivals_past (machine_request_observation history).
Proof.
  intros time. induction history as [|request rest IH]; simpl; intros selected Hin; [contradiction|].
  destruct (Qle_bool (lr_pending_arrival request) time) eqn:Harrival; [|contradiction].
  destruct Hin as [<-|Hin]; [apply Qle_bool_iff; exact Harrival|apply IH; exact Hin].
Qed.

Theorem machine_request_observation_complete history time :
  Forall (fun request => lr_pending_arrival request <= time) history ->
  machine_request_observation history time = history.
Proof.
  intros Hall. induction Hall; simpl; [reflexivity|].
  assert (Htrue : Qle_bool (lr_pending_arrival x) time = true) by (apply Qle_bool_iff; exact H).
  now rewrite Htrue,IHHall.
Qed.

Theorem machine_request_selection history nextId size service :
  Forall (fun request => lr_pending_arrival request <= lr_service_clock service) history ->
  lr_stream_selection
    (machine_request_observation (history ++ [lr_round_request nextId size service]))
    history (lr_round_request nextId size service).
Proof.
  intros Hpast. exists []. change (machine_request_observation
    (history ++ [lr_round_request nextId size service]) (lr_service_clock service) =
    history ++ [lr_round_request nextId size service]).
  apply machine_request_observation_complete. apply Forall_app. split; [exact Hpast|].
  constructor; [apply Qle_refl|constructor].
Qed.

Lemma machine_request_nodup_snoc {A : Type} (items : list A) item :
  NoDup items -> ~ In item items -> NoDup (items ++ [item]).
Proof.
  intros Hids. induction Hids; simpl; intros Hfresh.
  - constructor; [simpl; tauto|constructor].
  - constructor.
    + intros Hin. apply in_app_iff in Hin as [Hin|[Heq|[]]]; [contradiction|].
      apply Hfresh. left; symmetry; exact Heq.
    + apply IHHids. intros Hin. apply Hfresh; right; exact Hin.
Qed.

Theorem machine_request_fresh history nextId size service :
  lr_event_stable_ids history ->
  Forall (fun request => (lr_pending_id request < nextId)%nat) history ->
  lr_event_stable_ids (history ++ [lr_round_request nextId size service]).
Proof.
  intros Hids Hpast. unfold lr_event_stable_ids in *. rewrite map_app; simpl.
  apply machine_request_nodup_snoc; [exact Hids|].
  intros Hin. apply in_map_iff in Hin as [request [Hequal Hrequest]].
  apply Forall_forall with (x := request) in Hpast; [simpl in Hequal; lia|exact Hrequest].
Qed.

Theorem machine_request_observation_causal history departures :
  lr_event_departures_causal history departures ->
  lr_stream_departures_causal (machine_request_observation history) departures.
Proof.
  intros Hcausal horizon request Hin time departure Hdeparture Hid.
  eapply Hcausal; [|exact Hdeparture|exact Hid].
  destruct (machine_request_observation_prefix history horizon) as [suffix Hsuffix].
  rewrite Hsuffix. apply in_or_app; left; exact Hin.
Qed.

Lemma machine_request_completed_same_id departures first second time :
  lr_pending_id first = lr_pending_id second ->
  lr_event_completed departures first time = lr_event_completed departures second time.
Proof. intros Hid. unfold lr_event_completed. now rewrite Hid. Qed.

Lemma machine_request_fifo_nil departures : lr_event_fifo [] departures.
Proof.
  intros before request after Hsplit.
  destruct before; discriminate.
Qed.

Lemma machine_request_fifo_tail first rest departures :
  lr_event_fifo (first :: rest) departures -> lr_event_fifo rest departures.
Proof.
  intros Hfifo before request after Hsplit later Hin time Hcomplete.
  eapply (Hfifo (first :: before) request after); simpl; [now rewrite Hsplit|exact Hin|exact Hcomplete].
Qed.

Lemma machine_request_fifo_head first rest departures :
  lr_event_fifo (first :: rest) departures ->
  forall later, In later rest -> forall time,
    lr_event_completed departures later time = true -> lr_event_completed departures first time = true.
Proof. intros Hfifo later Hin time Hcomplete. eapply (Hfifo [] first rest); eauto. Qed.

Lemma machine_request_fifo_cons first rest departures :
  (forall later, In later rest -> forall time,
    lr_event_completed departures later time = true -> lr_event_completed departures first time = true) ->
  lr_event_fifo rest departures -> lr_event_fifo (first :: rest) departures.
Proof.
  intros Hhead Htail before request after Hsplit later Hin time Hcomplete.
  destruct before as [|previous before]; simpl in Hsplit; inversion Hsplit; subst.
  - eapply Hhead; eauto.
  - eapply (Htail before request after); eauto.
Qed.

Lemma machine_request_fifo_prefix before after departures :
  lr_event_fifo (before ++ after) departures -> lr_event_fifo before departures.
Proof.
  intros Hfifo first request rest Hsplit later Hin time Hcomplete.
  eapply (Hfifo first request (rest ++ after)).
  - rewrite Hsplit, <- app_assoc; reflexivity.
  - apply in_or_app; left; exact Hin.
  - exact Hcomplete.
Qed.

Lemma machine_request_fifo_filter predicate requests departures :
  lr_event_fifo requests departures -> lr_event_fifo (filter predicate requests) departures.
Proof.
  induction requests as [|first rest IH]; simpl; intros Hfifo; [apply machine_request_fifo_nil|].
  pose proof (machine_request_fifo_tail _ _ _ Hfifo) as Htail.
  destruct (predicate first); [apply machine_request_fifo_cons|apply IH; exact Htail].
  - intros later Hin time Hcomplete. apply filter_In in Hin as [Hin _].
    eapply machine_request_fifo_head; eauto.
  - apply IH; exact Htail.
Qed.

Lemma machine_request_fifo_annotate rho requests state departures :
  lr_event_fifo requests departures -> lr_event_fifo (lr_pending_annotate rho requests state) departures.
Proof.
  revert state. induction requests as [|first rest IH]; intros state Hfifo; simpl.
  - apply machine_request_fifo_nil.
  - apply machine_request_fifo_cons.
    + intros later Hin time Hcomplete.
      assert (HidIn : In (lr_pending_id later) (map lr_pending_id rest)).
      { rewrite <- (lr_pending_annotation_ids rho rest (lr_pending_partition_step rho state first)).
        apply in_map; exact Hin. }
      apply in_map_iff in HidIn as [original [Hid Horiginal]].
      change (lr_event_completed departures first time = true).
      eapply (machine_request_fifo_head first rest departures Hfifo original Horiginal time).
      rewrite (machine_request_completed_same_id departures original later time Hid); exact Hcomplete.
    + apply IH. eapply machine_request_fifo_tail; exact Hfifo.
Qed.

Theorem machine_request_observation_fifo rho history departures :
  lr_event_fifo history departures ->
  lr_stream_fifo rho (machine_request_observation history) departures.
Proof.
  intros Hfifo horizon owner. unfold lr_event_owner_requests,lr_stream_catalogue,lr_pending_catalogue.
  apply machine_request_fifo_filter, machine_request_fifo_annotate.
  destruct (machine_request_observation_prefix history horizon) as [suffix Hsuffix].
  rewrite Hsuffix in Hfifo. eapply machine_request_fifo_prefix; exact Hfifo.
Qed.

(* Prior FIFO is an invariant of completed blocking rounds. Merely requiring
   all prior requests to finish by the new arrival would not establish their
   historical order. The new request adds one last element: whenever it has
   completed, causality and persistent observations show all prior requests
   have completed too. *)
Theorem machine_request_fifo_snoc history request departures :
  lr_departure_prefix_coherent departures -> lr_event_fifo history departures ->
  (forall previous, In previous history ->
    lr_event_completed_by departures previous (lr_pending_arrival request)) ->
  lr_event_departures_causal [request] departures ->
  lr_event_fifo (history ++ [request]) departures.
Proof.
  intros Hcoherent Hfifo. induction history as [|first rest IH]; intros Hold Hcausal; simpl.
  - apply machine_request_fifo_cons; [intros later Hin; contradiction|apply machine_request_fifo_nil].
  - apply machine_request_fifo_cons.
    + intros later Hin time Hcomplete. apply in_app_iff in Hin as [Hin|[Hequal|[]]].
      * eapply machine_request_fifo_head; eauto.
      * subst later. apply lr_event_completed_spec in Hcomplete as [departure [Hin [Hid Htime]]].
        assert (Harrival : lr_pending_arrival request <= time).
        { pose proof (Hcausal request ltac:(simpl; auto) time departure Hin Hid); lra. }
        apply lr_event_completed_spec. eapply lr_event_completion_persistent; [exact Hcoherent|exact Harrival|].
        apply Hold; simpl; auto.
    + apply IH.
      * eapply machine_request_fifo_tail; exact Hfifo.
      * intros previous Hin. apply Hold; simpl; auto.
      * exact Hcausal.
Qed.

Theorem machine_request_blocking_fifo rho history nextId size service departures :
  lr_departure_prefix_coherent departures -> lr_event_fifo history departures ->
  (forall previous, In previous history -> lr_event_completed_by departures previous (lr_service_clock service)) ->
  lr_event_departures_causal [lr_round_request nextId size service] departures ->
  lr_stream_fifo rho
    (machine_request_observation (history ++ [lr_round_request nextId size service])) departures.
Proof.
  intros Hcoherent Hfifo Hold Hcausal. apply machine_request_observation_fifo.
  eapply machine_request_fifo_snoc; eauto.
Qed.

(* Prefix persistence alone permits an event to be published later than its
   timestamp. Actual resume additionally needs timely observation. This is
   an explicit event-trace property, never inferred from prefix coherence or
   from the fact that completion eventually occurs by an LR deadline. *)
Definition machine_departures_visible (departures : lr_departure_trace) :=
  forall observation departure, In departure (departures observation) ->
    In departure (departures (lr_departure_time departure)).

Theorem machine_departure_completed_at_clock departures request observation departure clock :
  machine_departures_visible departures -> lr_departure_prefix_coherent departures ->
  In departure (departures observation) -> lr_departure_id departure = lr_pending_id request ->
  lr_departure_time departure <= clock -> lr_event_completed_by departures request clock.
Proof.
  intros Hvisible Hcoherent Hin Hid Hclock.
  eapply lr_event_completion_persistent; [exact Hcoherent|exact Hclock|].
  exists departure. split; [eapply Hvisible; exact Hin|]. split; [exact Hid|apply Qle_refl].
Qed.

(* A log of actual departure events has this visibility property when queried
   by timestamps. This is not a list of preassigned pending finishes. Prefix
   coherence of this filtering additionally depends on chronological log
   order and is not asserted by the visibility adapter. *)
Definition machine_departure_observation (events : list lr_departure_event) time :=
  filter (fun departure => Qle_bool (lr_departure_time departure) time) events.

Theorem machine_departure_observation_visible events :
  machine_departures_visible (machine_departure_observation events).
Proof.
  intros observation departure Hin. unfold machine_departure_observation in *.
  apply filter_In in Hin as [Hin _]. apply filter_In. split; [exact Hin|].
  apply Qle_bool_iff, Qle_refl.
Qed.

Print Assumptions machine_request_observation_coherent.
Print Assumptions machine_request_observation_stable_ids.
Print Assumptions machine_request_selection.
Print Assumptions machine_request_fresh.
Print Assumptions machine_request_observation_causal.
Print Assumptions machine_request_observation_fifo.
Print Assumptions machine_request_fifo_snoc.
Print Assumptions machine_request_blocking_fifo.
Print Assumptions machine_departure_completed_at_clock.
Print Assumptions machine_departure_observation_visible.
