(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.

   Departure-event foundations for requests that have not yet finished.
   Requests contain arrivals and sizes, but no preassigned finishing time.
   A finite immutable catalogue can contain pending requests.  At each rational
   observation time a trace supplies a finite list of actual departure events.
   Completion is witnessed by one of those events; no least rational time or
   choice of a future finishing time is used.

   Owner service counts completed packets of that owner only.  FIFO and
   positive sizes imply that sufficient owner service completes every earlier
   owner prefix.  The pending LR service contract remains a visible model
   premise.  Deriving that contract, catalogue/owner correspondence and trace
   coherence from the paper and machine are separate adapter obligations. *)
From Stdlib Require Import QArith Qminmax Lqa Lia Lists.List Bool Arith.
From WcetProof Require Import LRArithmetic LRService LRCompletion.
Import ListNotations.
Local Open Scope Q_scope.

Record lr_pending_request := LRPendingRequest {
  lr_pending_id : nat;
  lr_pending_owner : nat;
  lr_pending_arrival : Q;
  lr_pending_size : Q
}.

Record lr_departure_event := LRDepartureEvent {
  lr_departure_id : nat;
  lr_departure_time : Q
}.

Definition lr_departure_trace := Q -> list lr_departure_event.

Definition lr_event_completed (trace : lr_departure_trace)
    (request : lr_pending_request) (time : Q) : bool :=
  existsb (fun departure =>
    Nat.eqb (lr_departure_id departure) (lr_pending_id request) &&
    Qle_bool (lr_departure_time departure) time) (trace time).

Definition lr_event_completed_by (trace : lr_departure_trace)
    (request : lr_pending_request) (time : Q) : Prop :=
  exists departure, In departure (trace time) /\
    lr_departure_id departure = lr_pending_id request /\
    lr_departure_time departure <= time.

Theorem lr_event_completed_spec trace request time :
  lr_event_completed trace request time = true <->
  lr_event_completed_by trace request time.
Proof.
  unfold lr_event_completed, lr_event_completed_by. rewrite existsb_exists.
  split; intros [departure [Hin H]]; exists departure; split; [exact Hin| |exact Hin|].
  - apply andb_true_iff in H as [Hid Htime].
    apply Nat.eqb_eq in Hid. apply Qle_bool_iff in Htime. auto.
  - destruct H as [Hid Htime]. apply andb_true_iff. split.
    + apply Nat.eqb_eq; exact Hid.
    + apply Qle_bool_iff; exact Htime.
Qed.

Definition lr_departure_prefix_coherent (trace : lr_departure_trace) :=
  forall earlier later, earlier <= later ->
    exists suffix, trace later = trace earlier ++ suffix.

Definition lr_departure_trace_extensional (trace : lr_departure_trace) :=
  forall first second, first == second -> trace first = trace second.

Theorem lr_departure_coherent_extensional trace :
  lr_departure_prefix_coherent trace -> lr_departure_trace_extensional trace.
Proof.
  intros Htrace first second Hequiv.
  destruct (Htrace first second ltac:(lra)) as [forward Hforward].
  destruct (Htrace second first ltac:(lra)) as [backward Hbackward].
  pose proof (f_equal (@length lr_departure_event) Hforward) as Hlenforward.
  pose proof (f_equal (@length lr_departure_event) Hbackward) as Hlenbackward.
  rewrite !length_app in Hlenforward, Hlenbackward.
  assert (Hempty : length forward = 0%nat) by lia.
  apply length_zero_iff_nil in Hempty; subst forward.
  rewrite app_nil_r in Hforward. symmetry; exact Hforward.
Qed.

Theorem lr_event_completion_time_equiv trace request first second :
  lr_departure_trace_extensional trace -> first == second ->
  lr_event_completed_by trace request first ->
  lr_event_completed_by trace request second.
Proof.
  intros Htrace Hequiv [departure [Hin [Hid Htime]]].
  exists departure. split; [rewrite <- (Htrace first second Hequiv); exact Hin|].
  split; [exact Hid|lra].
Qed.

Theorem lr_event_completion_persistent trace request earlier later :
  lr_departure_prefix_coherent trace -> earlier <= later ->
  lr_event_completed_by trace request earlier ->
  lr_event_completed_by trace request later.
Proof.
  intros Htrace Htime [departure [Hin [Hid Hdepart]]].
  destruct (Htrace earlier later Htime) as [suffix Hsuffix].
  exists departure. split.
  - rewrite Hsuffix. apply in_or_app; left; exact Hin.
  - split; [exact Hid|lra].
Qed.

Definition lr_event_departures_causal requests (trace : lr_departure_trace) :=
  forall request, In request requests -> forall time departure,
    In departure (trace time) -> lr_departure_id departure = lr_pending_id request ->
    lr_pending_arrival request <= lr_departure_time departure.

Definition lr_event_stable_ids requests := NoDup (map lr_pending_id requests).

Theorem lr_event_stable_identity requests first second :
  lr_event_stable_ids requests -> In first requests -> In second requests ->
  lr_pending_id first = lr_pending_id second -> first = second.
Proof.
  unfold lr_event_stable_ids. induction requests as [|request rest IH]; simpl;
    intros Hids Hfirst Hsecond Hid; [contradiction|].
  inversion Hids as [|id ids Hfresh Hrest]; subst.
  destruct Hfirst as [<-|Hfirst]; destruct Hsecond as [<-|Hsecond]; auto.
  - exfalso. apply Hfresh. rewrite Hid. apply in_map; exact Hsecond.
  - exfalso. apply Hfresh. rewrite <- Hid. apply in_map; exact Hfirst.
Qed.

Fixpoint lr_event_work (requests : list lr_pending_request) : Q :=
  match requests with
  | [] => 0
  | request :: rest => lr_pending_size request + lr_event_work rest
  end.

Fixpoint lr_event_served (requests : list lr_pending_request)
    (trace : lr_departure_trace) (time : Q) : Q :=
  match requests with
  | [] => 0
  | request :: rest =>
      (if lr_event_completed trace request time then lr_pending_size request else 0) +
      lr_event_served rest trace time
  end.

Definition lr_event_positive requests :=
  Forall (fun request => 0 < lr_pending_size request) requests.

Definition lr_event_fifo requests (trace : lr_departure_trace) :=
  forall before request after, requests = before ++ request :: after ->
    forall later, In later after -> forall time,
      lr_event_completed trace later time = true ->
      lr_event_completed trace request time = true.

Definition lr_event_owner_requests owner requests :=
  filter (fun request => Nat.eqb (lr_pending_owner request) owner) requests.

Definition lr_event_owner_service owner requests trace time :=
  lr_event_served (lr_event_owner_requests owner requests) trace time.

Lemma lr_event_work_app before after :
  lr_event_work (before ++ after) == lr_event_work before + lr_event_work after.
Proof. induction before; simpl; [ring|]. rewrite IHbefore; ring. Qed.

Lemma lr_event_served_app before after trace time :
  lr_event_served (before ++ after) trace time ==
    lr_event_served before trace time + lr_event_served after trace time.
Proof. induction before; simpl; [ring|]. rewrite IHbefore; ring. Qed.

Lemma lr_event_work_nonnegative requests :
  lr_event_positive requests -> 0 <= lr_event_work requests.
Proof. intros H; induction H; simpl; lra. Qed.

Lemma lr_event_served_nonnegative requests trace time :
  lr_event_positive requests -> 0 <= lr_event_served requests trace time.
Proof.
  intros H; induction H; simpl; [lra|].
  destruct (lr_event_completed trace x time); lra.
Qed.

Lemma lr_event_served_at_most_work requests trace time :
  lr_event_positive requests -> lr_event_served requests trace time <= lr_event_work requests.
Proof.
  intros H; induction H; simpl; [lra|].
  destruct (lr_event_completed trace x time); lra.
Qed.

Lemma lr_event_no_completion_no_service requests trace time :
  (forall request, In request requests -> lr_event_completed trace request time = false) ->
  lr_event_served requests trace time == 0.
Proof.
  induction requests as [|request rest IH]; intros H; simpl; [reflexivity|].
  rewrite (H request ltac:(simpl; auto)). rewrite IH; [ring|].
  intros later Hin. apply H. simpl; auto.
Qed.

Theorem lr_event_fifo_pending_suffix before request after trace time :
  lr_event_fifo (before ++ request :: after) trace ->
  lr_event_completed trace request time = false ->
  lr_event_served (request :: after) trace time == 0.
Proof.
  intros Hfifo Hpending. apply lr_event_no_completion_no_service.
  intros later [<-|Hin]; [exact Hpending|].
  destruct (lr_event_completed trace later time) eqn:Hlater; [|reflexivity].
  pose proof (Hfifo before request after eq_refl later Hin time Hlater). congruence.
Qed.

Theorem lr_event_fifo_prefix_completion before request after trace time :
  lr_event_positive (before ++ request :: after) ->
  lr_event_fifo (before ++ request :: after) trace ->
  lr_event_work (before ++ [request]) <=
    lr_event_served (before ++ request :: after) trace time ->
  lr_event_completed_by trace request time.
Proof.
  intros Hpositive Hfifo Hwork. apply lr_event_completed_spec.
  destruct (lr_event_completed trace request time) eqn:Hdone; [reflexivity|].
  pose proof (lr_event_fifo_pending_suffix before request after trace time Hfifo Hdone) as Hzero.
  unfold lr_event_positive in Hpositive. apply Forall_app in Hpositive as [Hbefore Hrest].
  inversion Hrest; subst.
  rewrite lr_event_served_app, Hzero, lr_event_work_app in Hwork. simpl in Hwork.
  pose proof (lr_event_served_at_most_work before trace time Hbefore). exfalso; lra.
Qed.

Theorem lr_event_owner_prefix_completion owner requests before request after trace time :
  lr_event_owner_requests owner requests = before ++ request :: after ->
  lr_event_positive (lr_event_owner_requests owner requests) ->
  lr_event_fifo (lr_event_owner_requests owner requests) trace ->
  lr_event_work (before ++ [request]) <= lr_event_owner_service owner requests trace time ->
  lr_event_completed_by trace request time.
Proof.
  intros Howner Hpositive Hfifo Hwork. unfold lr_event_owner_service in Hwork.
  rewrite Howner in *. eapply lr_event_fifo_prefix_completion; eauto.
Qed.

Lemma lr_event_owner_member owner requests request :
  In request (lr_event_owner_requests owner requests) ->
  In request requests /\ lr_pending_owner request = owner.
Proof.
  unfold lr_event_owner_requests. rewrite filter_In. intros [Hin Howner].
  apply Nat.eqb_eq in Howner. auto.
Qed.

Theorem lr_event_owner_ignores_other owner request requests trace time :
  lr_pending_owner request <> owner ->
  lr_event_owner_service owner (request :: requests) trace time ==
    lr_event_owner_service owner requests trace time.
Proof.
  intros Hother. unfold lr_event_owner_service, lr_event_owner_requests; simpl.
  rewrite (proj2 (Nat.eqb_neq _ _) Hother). reflexivity.
Qed.

Theorem lr_event_service_extensional requests first second time :
  (forall request, In request requests ->
    lr_event_completed first request time = lr_event_completed second request time) ->
  lr_event_served requests first time == lr_event_served requests second time.
Proof.
  induction requests as [|request rest IH]; intros H; simpl; [reflexivity|].
  rewrite (H request ltac:(simpl; auto)), IH; [reflexivity|].
  intros later Hin. apply H; simpl; auto.
Qed.

Theorem lr_event_duplicate_departures_no_extra_service requests trace time :
  lr_event_served requests (fun t => trace t ++ trace t) time ==
    lr_event_served requests trace time.
Proof.
  apply lr_event_service_extensional. intros request _.
  unfold lr_event_completed. rewrite existsb_app, orb_diag. reflexivity.
Qed.

Theorem lr_event_served_monotone requests trace earlier later :
  lr_event_positive requests -> lr_departure_prefix_coherent trace ->
  earlier <= later ->
  lr_event_served requests trace earlier <= lr_event_served requests trace later.
Proof.
  intros Hpositive Htrace Htime. induction Hpositive; simpl; [lra|].
  destruct (lr_event_completed trace x earlier) eqn:He;
    destruct (lr_event_completed trace x later) eqn:Hl; try lra.
  apply lr_event_completed_spec in He.
  pose proof (lr_event_completion_persistent trace x earlier later Htrace Htime He) as Hlater.
  apply lr_event_completed_spec in Hlater. congruence.
Qed.

(* The service contract is evaluated for the whole owning catalogue, while
   the required work is only the prefix ending at the selected request.
   Later owner requests cannot justify false completion: FIFO is checked
   over that same catalogue.  An arbitrary finite arrival prefix is not
   silently identified with its complete future owner. *)
Theorem lr_event_pending_deadline_completion theta rho owner requests
    before request after trace base :
  0 <= theta -> 0 < rho ->
  lr_event_owner_requests owner requests = before ++ request :: after ->
  lr_event_positive (lr_event_owner_requests owner requests) ->
  lr_event_fifo (lr_event_owner_requests owner requests) trace ->
  lr_pending_service theta rho
    {| lr_busy_base := base; lr_busy_work := lr_event_work (before ++ [request]) |}
    (lr_event_owner_service owner requests trace) ->
  lr_event_completed_by trace request
    (lr_busy_deadline theta rho
      {| lr_busy_base := base; lr_busy_work := lr_event_work (before ++ [request]) |}).
Proof.
  intros Htheta Hrate Howner Hpositive Hfifo Hservice.
  eapply lr_event_owner_prefix_completion; eauto.
  apply (lr_pending_service_reaches_work theta rho
    {| lr_busy_base := base; lr_busy_work := lr_event_work (before ++ [request]) |}
    (lr_event_owner_service owner requests trace)); try assumption.
  apply lr_event_work_nonnegative. unfold lr_event_positive in *.
  rewrite Howner, Forall_app in Hpositive. destruct Hpositive as [Hb Hr].
  apply Forall_app. split; [exact Hb|]. inversion Hr; subst; constructor; auto.
Qed.

Theorem lr_event_pending_departure_witness theta rho owner requests
    before request after trace base :
  0 <= theta -> 0 < rho ->
  lr_event_owner_requests owner requests = before ++ request :: after ->
  lr_event_positive (lr_event_owner_requests owner requests) ->
  lr_event_fifo (lr_event_owner_requests owner requests) trace ->
  lr_event_departures_causal requests trace ->
  lr_pending_service theta rho
    {| lr_busy_base := base; lr_busy_work := lr_event_work (before ++ [request]) |}
    (lr_event_owner_service owner requests trace) ->
  exists departure,
    In departure (trace (lr_busy_deadline theta rho
      {| lr_busy_base := base; lr_busy_work := lr_event_work (before ++ [request]) |})) /\
    lr_departure_id departure = lr_pending_id request /\
    lr_pending_arrival request <= lr_departure_time departure /\
    lr_departure_time departure <= lr_busy_deadline theta rho
      {| lr_busy_base := base; lr_busy_work := lr_event_work (before ++ [request]) |}.
Proof.
  intros Htheta Hrate Howner Hpositive Hfifo Hcausal Hservice.
  destruct (lr_event_pending_deadline_completion theta rho owner requests before request after
    trace base Htheta Hrate Howner Hpositive Hfifo Hservice) as [departure [Hin [Hid Htime]]].
  exists departure. repeat split; try assumption.
  eapply Hcausal; [|exact Hin|exact Hid].
  assert (Hmember : In request (lr_event_owner_requests owner requests)).
  { rewrite Howner. apply in_or_app; right; simpl; auto. }
  exact (proj1 (lr_event_owner_member owner requests request Hmember)).
Qed.

Theorem lr_event_pending_extended_completion theta rho previous arrival size owner requests
    before request after trace :
  0 <= theta -> 0 < rho ->
  lr_event_owner_requests owner requests = before ++ request :: after ->
  lr_event_positive (lr_event_owner_requests owner requests) ->
  lr_event_fifo (lr_event_owner_requests owner requests) trace ->
  lr_departure_trace_extensional trace ->
  lr_busy_work (lr_busy_extend rho previous arrival size) ==
    lr_event_work (before ++ [request]) ->
  lr_pending_service theta rho (lr_busy_extend rho previous arrival size)
    (lr_event_owner_service owner requests trace) ->
  lr_event_completed_by trace request
    (lr_finish theta rho arrival (lr_busy_deadline theta rho previous) size).
Proof.
  intros Htheta Hrate Howner Hpositive Hfifo Htrace Hwork Hservice.
  eapply lr_event_completion_time_equiv; [exact Htrace|apply lr_busy_extend_deadline|].
  eapply lr_event_owner_prefix_completion; eauto.
  rewrite <- Hwork. apply lr_pending_service_reaches_work; try assumption.
  rewrite Hwork. apply lr_event_work_nonnegative. unfold lr_event_positive in *.
  rewrite Howner, Forall_app in Hpositive. destruct Hpositive as [Hb Hr].
  apply Forall_app. split; [exact Hb|]. inversion Hr; subst; constructor; auto.
Qed.

Print Assumptions lr_event_fifo_prefix_completion.
Print Assumptions lr_event_pending_deadline_completion.
Print Assumptions lr_event_pending_departure_witness.
Print Assumptions lr_event_pending_extended_completion.
