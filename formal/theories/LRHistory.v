(* BSD-3-Clause; see formal/LICENSE.
   Immutable request histories, virtual busy-period ownership, and the
   cumulative-service interpretation needed by LRService.  Requests have
   positive size and are served in FIFO order within a busy period.
   A server's lower-service guarantee remains its explicit model contract;
   neither a particular arbiter nor Haskell pipeline correspondence is
   asserted by these theorems.
   Source interpretation: Stiliadis--Varma (1998), IEEE/ACM TON 6(5),
   DOI 10.1109/90.731196, Definition 3 and Definition 4 on p.612;
   completed-packet departures are specified on pp.612--613.
   https://www.cse.iitb.ac.in/~cs680/resources/lr_server.pdf *)
From Stdlib Require Import QArith Qminmax Lqa Lists.List Bool.
From WcetProof Require Import LRArithmetic LRService.
Import ListNotations.
Local Open Scope Q_scope.

Record lr_history_request := LRHistoryRequest {
  lr_request_arrival : Q;
  lr_request_size : Q;
  lr_request_finish : Q
}.

Fixpoint lr_history_work (requests : list lr_history_request) : Q :=
  match requests with
  | [] => 0
  | r :: rest => lr_request_size r + lr_history_work rest
  end.

Fixpoint lr_history_served (requests : list lr_history_request) (time : Q) : Q :=
  match requests with
  | [] => 0
  | r :: rest =>
      (if Qle_bool (lr_request_finish r) time then lr_request_size r else 0) +
      lr_history_served rest time
  end.

Definition lr_history_positive requests :=
  Forall (fun r => 0 < lr_request_size r) requests.

Definition lr_history_fifo requests :=
  forall before r after, requests = before ++ r :: after ->
    forall later, In later after -> lr_request_finish r <= lr_request_finish later.

Lemma lr_history_work_app xs ys :
  lr_history_work (xs ++ ys) == lr_history_work xs + lr_history_work ys.
Proof. induction xs; simpl; [ring|]. rewrite IHxs; ring. Qed.

Lemma lr_history_served_app xs ys time :
  lr_history_served (xs ++ ys) time ==
    lr_history_served xs time + lr_history_served ys time.
Proof. induction xs; simpl; [ring|]. rewrite IHxs; ring. Qed.

Lemma lr_history_work_nonnegative requests :
  lr_history_positive requests -> 0 <= lr_history_work requests.
Proof. intros H; induction H; simpl; lra. Qed.

Lemma lr_history_service_at_most_work requests time :
  lr_history_positive requests -> lr_history_served requests time <= lr_history_work requests.
Proof.
  intros H. induction H; simpl; [lra|].
  destruct (Qle_bool (lr_request_finish x) time); lra.
Qed.

Lemma lr_history_not_yet_served requests time :
  (forall r, In r requests -> time < lr_request_finish r) ->
  lr_history_served requests time == 0.
Proof.
  induction requests as [|r rest IH]; intros H; simpl; [reflexivity|].
  assert (Hfinish := H r ltac:(simpl; auto)).
  assert (Hfalse : Qle_bool (lr_request_finish r) time = false).
  { destruct (Qle_bool (lr_request_finish r) time) eqn:Hbool; [|reflexivity].
    apply Qle_bool_iff in Hbool. exfalso; lra. }
  rewrite Hfalse, IH; [ring|]. intros later Hin. apply H; simpl; auto.
Qed.

Theorem lr_history_fifo_prefix_completion before r after :
  lr_history_positive (before ++ r :: after) ->
  lr_history_fifo (before ++ r :: after) ->
  lr_completion_semantics (lr_history_work (before ++ [r]))
    (lr_history_served (before ++ r :: after)) (lr_request_finish r).
Proof.
  intros Hpositive Hfifo time Hwork.
  destruct (Qlt_le_dec time (lr_request_finish r)) as [Hpending|Hfinished];
    [|exact Hfinished].
  unfold lr_history_positive in Hpositive.
  apply Forall_app in Hpositive as [Hbefore Hrest]. inversion Hrest; subst.
  assert (Hzero : lr_history_served (r :: after) time == 0).
  { apply lr_history_not_yet_served. intros later [<-|Hin]; [exact Hpending|].
    pose proof (Hfifo before r after eq_refl later Hin). lra. }
  rewrite lr_history_served_app, Hzero in Hwork.
  rewrite lr_history_work_app in Hwork. simpl in Hwork.
  pose proof (lr_history_service_at_most_work before time Hbefore). lra.
Qed.

Fixpoint lr_history_last_completion requests : Q :=
  match requests with
  | [] => 0
  | r :: rest => Qmax (lr_request_finish r) (lr_history_last_completion rest)
  end.

Lemma lr_history_completion_bounded requests r : In r requests ->
  lr_request_finish r <= lr_history_last_completion requests.
Proof.
  induction requests as [|x rest IH]; intros Hin; simpl in *; [contradiction|].
  destruct Hin as [<-|Hin].
  - apply Q.le_max_l.
  - eapply Qle_trans; [apply IH; exact Hin|apply Q.le_max_r].
Qed.

Record lr_history_period := LRHistoryPeriod {
  lr_period_base : Q;
  lr_period_requests : list lr_history_request
}.

Definition lr_period_block period : lr_busy_block :=
  {| lr_busy_base := lr_period_base period;
     lr_busy_work := lr_history_work (lr_period_requests period) |}.

Definition lr_period_deadline theta rho period :=
  lr_busy_deadline theta rho (lr_period_block period).

Definition lr_period_service theta rho period :=
  lr_server_service theta rho (lr_period_base period)
    (lr_history_last_completion (lr_period_requests period))
    (lr_history_served (lr_period_requests period)).

Theorem lr_period_prefix_finish_bound theta rho period before r after :
  0 <= theta -> 0 < rho ->
  lr_period_requests period = before ++ r :: after ->
  lr_history_positive (lr_period_requests period) ->
  lr_history_fifo (lr_period_requests period) ->
  lr_period_service theta rho period ->
  lr_request_finish r <= lr_busy_deadline theta rho
    {| lr_busy_base := lr_period_base period;
       lr_busy_work := lr_history_work (before ++ [r]) |}.
Proof.
  intros Htheta Hrate Hrequests Hpositive Hfifo Hservice.
  eapply lr_server_implies_finish with
    (served := lr_history_served (lr_period_requests period))
    (lastFinish := lr_history_last_completion (lr_period_requests period));
    simpl; eauto.
  - apply lr_history_work_nonnegative.
    unfold lr_history_positive in *. rewrite Hrequests in Hpositive.
    apply Forall_app in Hpositive as [Hb Hr]. apply Forall_app. split; [exact Hb|].
    inversion Hr; subst; constructor; [assumption|constructor].
  - apply lr_history_completion_bounded. rewrite Hrequests. apply in_or_app; right; simpl; auto.
  - rewrite Hrequests in *. eapply lr_history_fifo_prefix_completion; eauto.
Qed.

Definition lr_period_start r := LRHistoryPeriod (lr_request_arrival r) [r].
Definition lr_period_add p r := LRHistoryPeriod (lr_period_base p) (lr_period_requests p ++ [r]).
Definition lr_period_continues rho p r :=
  Qle_bool (lr_request_arrival r) (lr_busy_end rho (lr_period_block p)).

Inductive lr_virtual_busy_period rho : lr_history_period -> Prop :=
| LRBusyStart r : lr_virtual_busy_period rho (lr_period_start r)
| LRBusyExtend p r : lr_virtual_busy_period rho p ->
    lr_period_continues rho p r = true ->
    lr_virtual_busy_period rho (lr_period_add p r).

Lemma lr_period_add_deadline theta rho p r : lr_period_continues rho p r = true ->
  lr_period_deadline theta rho (lr_period_add p r) ==
  lr_finish theta rho (lr_request_arrival r) (lr_period_deadline theta rho p)
    (lr_request_size r).
Proof.
  intros H. unfold lr_period_continues in H; apply Qle_bool_iff in H.
  unfold lr_finish. rewrite Q.max_r.
  - unfold lr_period_deadline, lr_busy_deadline, lr_busy_end, lr_period_block,
      lr_period_add; simpl. rewrite lr_history_work_app; simpl. unfold Qdiv. ring.
  - unfold lr_period_deadline, lr_busy_deadline. lra.
Qed.

Lemma lr_period_new_deadline theta rho p r : lr_period_continues rho p r = false ->
  lr_period_deadline theta rho (lr_period_start r) ==
  lr_finish theta rho (lr_request_arrival r) (lr_period_deadline theta rho p)
    (lr_request_size r).
Proof.
  intros H.
  assert (Hafter : lr_busy_end rho (lr_period_block p) < lr_request_arrival r).
  { unfold lr_period_continues in H.
    destruct (Qlt_le_dec (lr_busy_end rho (lr_period_block p)) (lr_request_arrival r));
      [assumption|]. apply Qle_bool_iff in q. congruence. }
  unfold lr_finish. rewrite Q.max_l.
  - unfold lr_period_deadline, lr_busy_deadline, lr_busy_end, lr_period_block,
      lr_period_start; simpl. unfold Qdiv. ring.
  - unfold lr_period_deadline, lr_busy_deadline. lra.
Qed.

Record lr_history_partition_state := LRHistoryPartitionState {
  lr_periods_completed : list lr_history_period;
  lr_period_current : option lr_history_period
}.

Definition lr_state_periods state := lr_periods_completed state ++
  match lr_period_current state with None => [] | Some p => [p] end.

Definition lr_history_step rho state r :=
  match lr_period_current state with
  | None => LRHistoryPartitionState (lr_periods_completed state) (Some (lr_period_start r))
  | Some p =>
      if lr_period_continues rho p r
      then LRHistoryPartitionState (lr_periods_completed state) (Some (lr_period_add p r))
      else LRHistoryPartitionState (lr_periods_completed state ++ [p]) (Some (lr_period_start r))
  end.

Fixpoint lr_history_fold rho requests state :=
  match requests with
  | [] => state
  | r :: rest => lr_history_fold rho rest (lr_history_step rho state r)
  end.

Definition lr_history_empty := LRHistoryPartitionState [] None.
Definition lr_history_partition rho requests :=
  lr_state_periods (lr_history_fold rho requests lr_history_empty).

Lemma lr_history_fold_app rho xs ys state :
  lr_history_fold rho (xs ++ ys) state =
  lr_history_fold rho ys (lr_history_fold rho xs state).
Proof. revert state; induction xs; intros; simpl; [reflexivity|apply IHxs]. Qed.

Definition lr_period_extends small large :=
  lr_period_base small = lr_period_base large /\
  exists later, lr_period_requests large = lr_period_requests small ++ later.

Lemma lr_period_extends_refl p : lr_period_extends p p.
Proof. split; [reflexivity|exists []; rewrite app_nil_r; reflexivity]. Qed.

Lemma lr_period_extends_trans p q r :
  lr_period_extends p q -> lr_period_extends q r -> lr_period_extends p r.
Proof.
  intros [Hbase [later Hlater]] [Hbase' [later' Hlater']]. split; [congruence|].
  exists (later ++ later'). rewrite Hlater', Hlater, app_assoc; reflexivity.
Qed.

Lemma lr_history_step_preserves_ownership rho state r p :
  In p (lr_state_periods state) ->
  exists q, In q (lr_state_periods (lr_history_step rho state r)) /\ lr_period_extends p q.
Proof.
  destruct state as [completed current]. unfold lr_history_step, lr_state_periods; simpl.
  destruct current as [active|]; simpl.
  - intros Hin. apply in_app_iff in Hin as [Hdone|Hactive].
    + exists p. split; [|apply lr_period_extends_refl].
      destruct (lr_period_continues rho active r); simpl; apply in_or_app; left;
        [assumption|apply in_or_app; left; assumption].
    + destruct Hactive as [<-|[]]. destruct (lr_period_continues rho active r); simpl.
      * exists (lr_period_add active r). split.
        -- apply in_or_app; right; simpl; auto.
        -- split; [reflexivity|exists [r]; reflexivity].
      * exists active. split; [|apply lr_period_extends_refl].
        apply in_or_app; left. apply in_or_app; right; simpl; auto.
  - rewrite app_nil_r. intros Hin. exists p. split; [|apply lr_period_extends_refl].
    apply in_or_app; left; assumption.
Qed.

Lemma lr_history_fold_preserves_ownership rho requests state p :
  In p (lr_state_periods state) ->
  exists q, In q (lr_state_periods (lr_history_fold rho requests state)) /\ lr_period_extends p q.
Proof.
  revert state p; induction requests as [|r rest IH]; intros state p Hp; simpl.
  - exists p; split; [assumption|apply lr_period_extends_refl].
  - destruct (lr_history_step_preserves_ownership rho state r p Hp) as [q [Hq Hpq]].
    destruct (IH _ _ Hq) as [last [Hlast Hqlast]].
    exists last. split; [assumption|eapply lr_period_extends_trans; eauto].
Qed.

Lemma lr_history_step_current rho state r :
  exists p before, lr_period_current (lr_history_step rho state r) = Some p /\
    lr_period_requests p = before ++ [r] /\
    In p (lr_state_periods (lr_history_step rho state r)).
Proof.
  destruct state as [completed [active|]]; unfold lr_history_step; simpl.
  - destruct (lr_period_continues rho active r).
    + exists (lr_period_add active r), (lr_period_requests active).
      split; [reflexivity|split; [reflexivity|]]. unfold lr_state_periods; simpl.
      apply in_or_app; right; simpl; auto.
    + exists (lr_period_start r), []. split; [reflexivity|split; [reflexivity|]].
      unfold lr_state_periods; simpl. apply in_or_app; right; simpl; auto.
  - exists (lr_period_start r), []. split; [reflexivity|split; [reflexivity|]].
    unfold lr_state_periods; simpl. apply in_or_app; right; simpl; auto.
Qed.

(* Every processed request has a derived prefix owner and a corresponding
   complete busy period in the final partition. No supplied ownership index
   can omit or move the request. *)
Theorem lr_history_request_ownership rho before r after :
  exists prefix whole earlier later,
    lr_period_current
      (lr_history_step rho (lr_history_fold rho before lr_history_empty) r) = Some prefix /\
    lr_period_requests prefix = earlier ++ [r] /\
    In whole (lr_history_partition rho (before ++ r :: after)) /\
    lr_period_base prefix = lr_period_base whole /\
    lr_period_requests whole = earlier ++ r :: later.
Proof.
  destruct (lr_history_step_current rho (lr_history_fold rho before lr_history_empty) r)
    as [prefix [earlier [Hcurrent [Hrequests Hin]]]].
  destruct (lr_history_fold_preserves_ownership rho after _ prefix Hin)
    as [whole [Hwhole [Hbase [later Hlater]]]].
  exists prefix, whole, earlier, later.
  split; [exact Hcurrent|split; [exact Hrequests|split]].
  - unfold lr_history_partition. rewrite lr_history_fold_app; simpl. exact Hwhole.
  - split; [exact Hbase|]. rewrite Hlater, Hrequests, <- app_assoc; reflexivity.
Qed.

Definition lr_state_requests state :=
  concat (map lr_period_requests (lr_state_periods state)).

Lemma lr_history_step_requests rho state r :
  lr_state_requests (lr_history_step rho state r) = lr_state_requests state ++ [r].
Proof.
  destruct state as [completed [active|]];
    unfold lr_state_requests, lr_history_step, lr_state_periods; simpl.
  - destruct (lr_period_continues rho active r); simpl;
      rewrite !map_app, !concat_app; simpl;
      unfold lr_period_start, lr_period_add; simpl;
      rewrite !app_nil_r, ?app_assoc; reflexivity.
  - rewrite !map_app, !concat_app; simpl; rewrite !app_nil_r; reflexivity.
Qed.

Lemma lr_history_fold_requests rho requests state :
  lr_state_requests (lr_history_fold rho requests state) = lr_state_requests state ++ requests.
Proof.
  revert state; induction requests as [|r rest IH]; intros state; simpl.
  - rewrite app_nil_r; reflexivity.
  - rewrite IH, lr_history_step_requests, <- app_assoc; reflexivity.
Qed.

Theorem lr_history_partition_exact rho requests :
  concat (map lr_period_requests (lr_history_partition rho requests)) = requests.
Proof.
  change (lr_state_requests (lr_history_fold rho requests lr_history_empty) = requests).
  rewrite lr_history_fold_requests; reflexivity.
Qed.

Lemma lr_history_period_segment rho requests period :
  In period (lr_history_partition rho requests) ->
  exists before after, requests = before ++ lr_period_requests period ++ after.
Proof.
  intros Hin. apply in_split in Hin as [left [right Hsplit]].
  exists (concat (map lr_period_requests left)), (concat (map lr_period_requests right)).
  rewrite <- (lr_history_partition_exact rho requests), Hsplit, map_app, concat_app.
  reflexivity.
Qed.

Lemma lr_history_positive_segment before requests after :
  lr_history_positive (before ++ requests ++ after) -> lr_history_positive requests.
Proof. unfold lr_history_positive. rewrite !Forall_app. tauto. Qed.

Lemma lr_history_fifo_segment before requests after :
  lr_history_fifo (before ++ requests ++ after) -> lr_history_fifo requests.
Proof.
  intros Hfifo localBefore r localAfter Hrequests later Hin.
  eapply (Hfifo (before ++ localBefore) r (localAfter ++ after)).
  - rewrite Hrequests. rewrite <- !app_assoc; reflexivity.
  - apply in_or_app; left; assumption.
Qed.

Definition lr_state_envelope theta rho state :=
  match lr_period_current state with
  | None => 0
  | Some p => lr_period_deadline theta rho p
  end.

Lemma lr_history_step_envelope theta rho state r :
  0 <= theta -> 0 <= lr_request_arrival r ->
  lr_state_envelope theta rho (lr_history_step rho state r) ==
  lr_finish theta rho (lr_request_arrival r) (lr_state_envelope theta rho state)
    (lr_request_size r).
Proof.
  intros Htheta Harrival. destruct state as [completed [active|]];
    unfold lr_state_envelope, lr_history_step; simpl.
  - destruct (lr_period_continues rho active r) eqn:Hcontinue; simpl.
    + apply lr_period_add_deadline; assumption.
    + apply lr_period_new_deadline; assumption.
  - unfold lr_finish. rewrite Q.max_l by lra.
    unfold lr_period_deadline, lr_busy_deadline, lr_busy_end, lr_period_block,
      lr_period_start; simpl. unfold Qdiv; ring.
Qed.

Definition lr_history_envelope theta rho requests :=
  lr_state_envelope theta rho (lr_history_fold rho requests lr_history_empty).

Theorem lr_history_envelope_recurrence theta rho before r :
  0 <= theta -> 0 <= lr_request_arrival r ->
  lr_history_envelope theta rho (before ++ [r]) ==
  lr_finish theta rho (lr_request_arrival r) (lr_history_envelope theta rho before)
    (lr_request_size r).
Proof.
  intros Htheta Harrival. unfold lr_history_envelope.
  rewrite lr_history_fold_app; simpl. apply lr_history_step_envelope; assumption.
Qed.

(* This theorem discharges the earlier service-prefix completion and ownership
   hypotheses using the immutable request sequence and computed partition.
   The model premise is the lower SERVICE curve on each computed period;
   the conclusion is the finish recurrence for every request in the history. *)
Theorem lr_history_server_finish_recurrence theta rho requests :
  0 <= theta -> 0 < rho ->
  lr_history_positive requests -> lr_history_fifo requests ->
  (forall p, In p (lr_history_partition rho requests) -> lr_period_service theta rho p) ->
  forall before r after, requests = before ++ r :: after ->
    0 <= lr_request_arrival r ->
    lr_request_finish r <=
      lr_finish theta rho (lr_request_arrival r) (lr_history_envelope theta rho before)
        (lr_request_size r).
Proof.
  intros Htheta Hrate Hpositive Hfifo Hserver before r after Hrequests Harrival.
  destruct (lr_history_request_ownership rho before r after)
    as [prefix [whole [earlier [later [Hcurrent [Hprefix [Hin [Hbase Hwhole]]]]]]]].
  rewrite <- Hrequests in Hin.
  destruct (lr_history_period_segment rho requests whole Hin) as [first [last Hsegment]].
  assert (HpositiveWhole : lr_history_positive (lr_period_requests whole)).
  { eapply lr_history_positive_segment. rewrite <- Hsegment; exact Hpositive. }
  assert (HfifoWhole : lr_history_fifo (lr_period_requests whole)).
  { eapply lr_history_fifo_segment. rewrite <- Hsegment; exact Hfifo. }
  pose proof (lr_period_prefix_finish_bound theta rho whole earlier r later
    Htheta Hrate Hwhole HpositiveWhole HfifoWhole (Hserver whole Hin)) as Hfinish.
  assert (HprefixBound : lr_request_finish r <= lr_period_deadline theta rho prefix).
  { unfold lr_period_deadline, lr_period_block. rewrite Hprefix, Hbase. exact Hfinish. }
  pose proof (lr_history_step_envelope theta rho
    (lr_history_fold rho before lr_history_empty) r Htheta Harrival) as Henvelope.
  unfold lr_state_envelope at 1 in Henvelope. rewrite Hcurrent in Henvelope.
  unfold lr_history_envelope. rewrite <- Henvelope. exact HprefixBound.
Qed.

Lemma lr_history_step_virtual rho state r :
  Forall (lr_virtual_busy_period rho) (lr_state_periods state) ->
  Forall (lr_virtual_busy_period rho) (lr_state_periods (lr_history_step rho state r)).
Proof.
  destruct state as [completed [active|]];
    unfold lr_state_periods, lr_history_step; simpl.
  - rewrite Forall_app. intros [Hcompleted Hactive]. inversion Hactive; subst.
    destruct (lr_period_continues rho active r) eqn:Hcontinue; simpl;
      rewrite Forall_app; split.
    + exact Hcompleted.
    + constructor; [apply LRBusyExtend; assumption|constructor].
    + rewrite Forall_app; split; assumption.
    + constructor; [apply LRBusyStart|constructor].
  - rewrite app_nil_r. intros Hcompleted. rewrite Forall_app; split; [assumption|].
    constructor; [apply LRBusyStart|constructor].
Qed.

Lemma lr_history_fold_virtual rho requests state :
  Forall (lr_virtual_busy_period rho) (lr_state_periods state) ->
  Forall (lr_virtual_busy_period rho) (lr_state_periods (lr_history_fold rho requests state)).
Proof.
  revert state; induction requests; intros state H; simpl; [exact H|].
  apply IHrequests, lr_history_step_virtual, H.
Qed.

Theorem lr_history_partition_virtual rho requests :
  Forall (lr_virtual_busy_period rho) (lr_history_partition rho requests).
Proof. apply lr_history_fold_virtual. constructor. Qed.

Lemma lr_period_add_end rho p r :
  lr_busy_end rho (lr_period_block (lr_period_add p r)) ==
  lr_busy_end rho (lr_period_block p) + lr_request_size r / rho.
Proof.
  unfold lr_busy_end, lr_period_block, lr_period_add; simpl.
  rewrite lr_history_work_app; simpl. unfold Qdiv; ring.
Qed.

Lemma lr_request_service_time_nonnegative rho r :
  0 < rho -> 0 < lr_request_size r -> 0 <= lr_request_size r / rho.
Proof.
  intros Hr Hs. unfold Qdiv. apply Qmult_le_0_compat; [lra|].
  apply Qinv_le_0_compat; lra.
Qed.

Theorem lr_virtual_period_arrivals_before_end rho p :
  0 < rho -> lr_virtual_busy_period rho p ->
  lr_history_positive (lr_period_requests p) ->
  forall r, In r (lr_period_requests p) ->
    lr_request_arrival r <= lr_busy_end rho (lr_period_block p).
Proof.
  intros Hr Hbusy. induction Hbusy as [first|p next Hbusy IH Hcontinue]; intros Hpositive r Hin.
  - unfold lr_period_start in *; simpl in *.
    destruct Hin as [<-|[]]. inversion Hpositive; subst.
    pose proof (lr_request_service_time_nonnegative rho first Hr H1).
    unfold lr_busy_end, lr_period_block; simpl. unfold Qdiv in *; nra.
  - unfold lr_period_add in Hpositive, Hin; simpl in *.
    unfold lr_history_positive in Hpositive. apply Forall_app in Hpositive as [Hp Hnext].
    inversion Hnext; subst.
    pose proof (lr_request_service_time_nonnegative rho next Hr H1) as Hservice.
    rewrite lr_period_add_end.
    apply in_app_iff in Hin as [Hin|Hin].
    + specialize (IH Hp r Hin). lra.
    + destruct Hin as [<-|[]]. unfold lr_period_continues in Hcontinue.
      apply Qle_bool_iff in Hcontinue. lra.
Qed.

Fixpoint lr_history_arrived requests time : Q :=
  match requests with
  | [] => 0
  | r :: rest =>
      (if Qle_bool (lr_request_arrival r) time then lr_request_size r else 0) +
      lr_history_arrived rest time
  end.

Lemma lr_history_arrived_app xs ys time :
  lr_history_arrived (xs ++ ys) time == lr_history_arrived xs time + lr_history_arrived ys time.
Proof. induction xs; simpl; [ring|]. rewrite IHxs; ring. Qed.

Lemma lr_history_all_arrived requests time :
  (forall r, In r requests -> lr_request_arrival r <= time) ->
  lr_history_arrived requests time == lr_history_work requests.
Proof.
  induction requests as [|r rest IH]; intros H; simpl; [reflexivity|].
  assert (Hhere : Qle_bool (lr_request_arrival r) time = true).
  { apply Qle_bool_iff, H; simpl; auto. }
  rewrite Hhere, IH; [reflexivity|]. intros later Hin; apply H; simpl; auto.
Qed.

Lemma lr_work_rate_bound rho base work time :
  0 < rho -> time <= base + work / rho -> rho * (time - base) <= work.
Proof.
  intros Hr Htime.
  assert (Hidentity : rho * (work / rho) == work) by (field; lra).
  nra.
Qed.

(* The generated blocks satisfy the rate-busy demand condition, rather than
   merely carrying an arbitrary start/work pair. Together with chronological
   arrivals, the first request fixes the block's start and the strict restart
   condition below identifies gaps between these virtual busy periods. *)
Theorem lr_virtual_period_busy_demand rho p :
  0 < rho -> lr_virtual_busy_period rho p ->
  lr_history_positive (lr_period_requests p) ->
  forall time, lr_period_base p <= time ->
    time <= lr_busy_end rho (lr_period_block p) ->
    rho * (time - lr_period_base p) <= lr_history_arrived (lr_period_requests p) time.
Proof.
  intros Hr Hbusy. induction Hbusy as [first|p next Hbusy IH Hcontinue];
    intros Hpositive time Hstart Hend.
  - assert (Harrived : Qle_bool (lr_request_arrival first) time = true).
    { apply Qle_bool_iff. exact Hstart. }
    unfold lr_period_start in *; simpl in *.
    rewrite Harrived. unfold lr_busy_end, lr_period_block in Hend; simpl in Hend.
    assert (H : time <= lr_request_arrival first + lr_request_size first / rho).
    { unfold Qdiv in *; nra. }
    pose proof (lr_work_rate_bound rho (lr_request_arrival first) (lr_request_size first) time Hr H).
    lra.
  - assert (HpositiveParts := Hpositive).
    unfold lr_period_add, lr_history_positive in HpositiveParts; simpl in HpositiveParts.
    apply Forall_app in HpositiveParts as [Hp Hnext]. inversion Hnext; subst.
    destruct (Qlt_le_dec (lr_busy_end rho (lr_period_block p)) time) as [Hlate|Hearly].
    + rewrite lr_history_all_arrived.
      * eapply lr_work_rate_bound; [exact Hr|exact Hend].
      * intros r Hin. unfold lr_period_add in Hin; simpl in Hin.
        apply in_app_iff in Hin as [Hin|Hin].
        -- pose proof (lr_virtual_period_arrivals_before_end rho p Hr Hbusy Hp r Hin). lra.
        -- destruct Hin as [<-|[]]. unfold lr_period_continues in Hcontinue.
           apply Qle_bool_iff in Hcontinue; lra.
    + specialize (IH Hp time Hstart Hearly).
      unfold lr_period_add; simpl. rewrite lr_history_arrived_app; simpl.
      destruct (Qle_bool (lr_request_arrival next) time); lra.
Qed.

Theorem lr_period_restart_has_gap rho p r :
  lr_period_continues rho p r = false ->
  lr_busy_end rho (lr_period_block p) < lr_period_base (lr_period_start r).
Proof.
  unfold lr_period_continues, lr_period_start; simpl. intros H.
  destruct (Qlt_le_dec (lr_busy_end rho (lr_period_block p)) (lr_request_arrival r));
    [assumption|]. apply Qle_bool_iff in q; congruence.
Qed.

Definition lr_history_arrival_ordered requests :=
  forall before r after, requests = before ++ r :: after ->
    forall later, In later after -> lr_request_arrival r <= lr_request_arrival later.

Lemma lr_history_arrival_ordered_segment before requests after :
  lr_history_arrival_ordered (before ++ requests ++ after) -> lr_history_arrival_ordered requests.
Proof.
  intros Hordered localBefore r localAfter Hrequests later Hin.
  eapply (Hordered (before ++ localBefore) r (localAfter ++ after)).
  - rewrite Hrequests. rewrite <- !app_assoc; reflexivity.
  - apply in_or_app; left; assumption.
Qed.

Lemma lr_virtual_period_first_request rho p :
  lr_virtual_busy_period rho p -> exists first rest,
    lr_period_requests p = first :: rest /\ lr_period_base p = lr_request_arrival first.
Proof.
  intros H; induction H.
  - exists r, []; split; reflexivity.
  - destruct IHlr_virtual_busy_period as [first [rest [Hrequests Hbase]]].
    exists first, (rest ++ [r]); split.
    + unfold lr_period_add; simpl; rewrite Hrequests; reflexivity.
    + exact Hbase.
Qed.

Theorem lr_ordered_period_arrivals_after_base rho p :
  lr_virtual_busy_period rho p -> lr_history_arrival_ordered (lr_period_requests p) ->
  forall r, In r (lr_period_requests p) -> lr_period_base p <= lr_request_arrival r.
Proof.
  intros Hbusy Hordered r Hin.
  destruct (lr_virtual_period_first_request _ _ Hbusy) as [first [rest [Hrequests Hbase]]].
  rewrite Hrequests in Hin. rewrite Hbase. destruct Hin as [<-|Hin]; [apply Qle_refl|].
  eapply (Hordered [] first rest); [exact Hrequests|exact Hin].
Qed.

Theorem lr_history_partition_busy_conditions rho requests :
  0 < rho -> lr_history_positive requests -> lr_history_arrival_ordered requests ->
  forall p, In p (lr_history_partition rho requests) ->
    (forall r, In r (lr_period_requests p) ->
      lr_period_base p <= lr_request_arrival r <= lr_busy_end rho (lr_period_block p)) /\
    (forall time, lr_period_base p <= time -> time <= lr_busy_end rho (lr_period_block p) ->
      rho * (time - lr_period_base p) <= lr_history_arrived (lr_period_requests p) time).
Proof.
  intros Hr Hpositive Hordered p Hin.
  pose proof (lr_history_partition_virtual rho requests) as Hvirtual.
  apply Forall_forall with (x := p) in Hvirtual; [|exact Hin].
  destruct (lr_history_period_segment rho requests p Hin) as [before [after Hsegment]].
  assert (Hp : lr_history_positive (lr_period_requests p)).
  { apply lr_history_positive_segment with (before := before) (after := after).
    rewrite <- Hsegment; exact Hpositive. }
  assert (Ho : lr_history_arrival_ordered (lr_period_requests p)).
  { apply lr_history_arrival_ordered_segment with (before := before) (after := after).
    rewrite <- Hsegment; exact Hordered. }
  split.
  - intros r Hrin. split.
    + eapply lr_ordered_period_arrivals_after_base; eauto.
    + eapply lr_virtual_period_arrivals_before_end; eauto.
  - eapply lr_virtual_period_busy_demand; eauto.
Qed.

(* General service interpretation, including partial work. The earlier
   completed-request interpretation is the packet/impulse interpretation of
   Stiliadis--Varma (1998), pp.612--613. A fluid guarantee does not in general
   imply that packetized guarantee with unchanged latency. These definitions
   permit the fluid interpretation directly and keep that distinction explicit. *)
Fixpoint lr_progress_served (progress : lr_history_request -> Q -> Q) requests time : Q :=
  match requests with
  | [] => 0
  | r :: rest => progress r time + lr_progress_served progress rest time
  end.

Definition lr_progress_valid requests (progress : lr_history_request -> Q -> Q) : Prop :=
  (forall r, In r requests -> forall time, 0 <= progress r time <= lr_request_size r) /\
  (forall r, In r requests -> forall time,
    lr_request_size r <= progress r time -> lr_request_finish r <= time) /\
  (forall before r after, requests = before ++ r :: after ->
    forall later, In later after -> forall time,
      time < lr_request_finish r -> progress later time == 0).

Lemma lr_progress_served_app progress xs ys time :
  lr_progress_served progress (xs ++ ys) time ==
  lr_progress_served progress xs time + lr_progress_served progress ys time.
Proof. induction xs; simpl; [ring|]. rewrite IHxs; ring. Qed.

Lemma lr_progress_served_at_most_work progress requests time :
  (forall r, In r requests -> progress r time <= lr_request_size r) ->
  lr_progress_served progress requests time <= lr_history_work requests.
Proof.
  induction requests as [|r rest IH]; intros H; simpl; [lra|].
  assert (Hhere := H r ltac:(simpl; auto)).
  assert (Hrest : lr_progress_served progress rest time <= lr_history_work rest).
  { apply IH. intros later Hin. apply H; simpl; auto. }
  lra.
Qed.

Lemma lr_progress_served_zero progress requests time :
  (forall r, In r requests -> progress r time == 0) ->
  lr_progress_served progress requests time == 0.
Proof.
  induction requests as [|r rest IH]; intros H; simpl; [reflexivity|].
  rewrite (H r ltac:(simpl; auto)), IH; [ring|].
  intros later Hin; apply H; simpl; auto.
Qed.

Theorem lr_progress_prefix_completion progress before r after :
  lr_progress_valid (before ++ r :: after) progress ->
  lr_completion_semantics (lr_history_work (before ++ [r]))
    (lr_progress_served progress (before ++ r :: after)) (lr_request_finish r).
Proof.
  intros [Hbounds [Hcomplete Hfifo]] time Hwork.
  destruct (Qlt_le_dec time (lr_request_finish r)) as [Hpending|Hdone]; [|exact Hdone].
  assert (HrIn : In r (before ++ r :: after)) by (apply in_or_app; right; simpl; auto).
  assert (Hstrict : progress r time < lr_request_size r).
  { destruct (Qlt_le_dec (progress r time) (lr_request_size r)); [assumption|].
    pose proof (Hcomplete r HrIn time q). lra. }
  assert (Hbefore : lr_progress_served progress before time <= lr_history_work before).
  { apply lr_progress_served_at_most_work. intros earlier Hin.
    apply (proj2 (Hbounds earlier ltac:(apply in_or_app; left; exact Hin) time)). }
  assert (Hafter : lr_progress_served progress after time == 0).
  { apply lr_progress_served_zero. intros later Hin.
    eapply (Hfifo before r after eq_refl later Hin time Hpending). }
  rewrite lr_progress_served_app in Hwork; simpl in Hwork.
  rewrite Hafter, lr_history_work_app in Hwork; simpl in Hwork. lra.
Qed.

Lemma lr_progress_valid_segment progress before requests after :
  lr_progress_valid (before ++ requests ++ after) progress -> lr_progress_valid requests progress.
Proof.
  intros [Hbounds [Hcomplete Hfifo]].
  assert (Hin : forall r, In r requests -> In r (before ++ requests ++ after)).
  { intros r H. apply in_or_app; right; apply in_or_app; left; assumption. }
  split; [intros r H; apply Hbounds, Hin, H|split].
  - intros r H; apply Hcomplete, Hin, H.
  - intros localBefore r localAfter Hrequests later Hlater time Htime.
    eapply (Hfifo (before ++ localBefore) r (localAfter ++ after)).
    + rewrite Hrequests, <- !app_assoc; reflexivity.
    + apply in_or_app; left; exact Hlater.
    + exact Htime.
Qed.

Definition lr_progress_period_service theta rho progress period :=
  lr_server_service theta rho (lr_period_base period)
    (lr_history_last_completion (lr_period_requests period))
    (lr_progress_served progress (lr_period_requests period)).

Theorem lr_progress_period_prefix_finish_bound theta rho progress period before r after :
  0 <= theta -> 0 < rho ->
  lr_period_requests period = before ++ r :: after ->
  lr_history_positive (lr_period_requests period) ->
  lr_progress_valid (lr_period_requests period) progress ->
  lr_progress_period_service theta rho progress period ->
  lr_request_finish r <= lr_busy_deadline theta rho
    {| lr_busy_base := lr_period_base period;
       lr_busy_work := lr_history_work (before ++ [r]) |}.
Proof.
  intros Htheta Hrate Hrequests Hpositive Hprogress Hservice.
  eapply lr_server_implies_finish with
    (served := lr_progress_served progress (lr_period_requests period))
    (lastFinish := lr_history_last_completion (lr_period_requests period));
    simpl; eauto.
  - apply lr_history_work_nonnegative.
    unfold lr_history_positive in *. rewrite Hrequests in Hpositive.
    apply Forall_app in Hpositive as [Hb Hr]. apply Forall_app. split; [exact Hb|].
    inversion Hr; subst; constructor; [assumption|constructor].
  - apply lr_history_completion_bounded. rewrite Hrequests. apply in_or_app; right; simpl; auto.
  - rewrite Hrequests in *. apply lr_progress_prefix_completion; assumption.
Qed.

Theorem lr_progress_history_server_finish_recurrence theta rho requests progress :
  0 <= theta -> 0 < rho -> lr_history_positive requests ->
  lr_progress_valid requests progress ->
  (forall p, In p (lr_history_partition rho requests) ->
    lr_progress_period_service theta rho progress p) ->
  forall before r after, requests = before ++ r :: after ->
    0 <= lr_request_arrival r ->
    lr_request_finish r <=
      lr_finish theta rho (lr_request_arrival r) (lr_history_envelope theta rho before)
        (lr_request_size r).
Proof.
  intros Htheta Hrate Hpositive Hprogress Hserver before r after Hrequests Harrival.
  destruct (lr_history_request_ownership rho before r after)
    as [prefix [whole [earlier [later [Hcurrent [Hprefix [Hin [Hbase Hwhole]]]]]]]].
  rewrite <- Hrequests in Hin.
  destruct (lr_history_period_segment rho requests whole Hin) as [first [last Hsegment]].
  assert (HpositiveWhole : lr_history_positive (lr_period_requests whole)).
  { eapply lr_history_positive_segment. rewrite <- Hsegment; exact Hpositive. }
  assert (HprogressWhole : lr_progress_valid (lr_period_requests whole) progress).
  { eapply lr_progress_valid_segment. rewrite <- Hsegment; exact Hprogress. }
  pose proof (lr_progress_period_prefix_finish_bound theta rho progress whole earlier r later
    Htheta Hrate Hwhole HpositiveWhole HprogressWhole (Hserver whole Hin)) as Hfinish.
  assert (HprefixBound : lr_request_finish r <= lr_period_deadline theta rho prefix).
  { unfold lr_period_deadline, lr_period_block. rewrite Hprefix, Hbase. exact Hfinish. }
  pose proof (lr_history_step_envelope theta rho
    (lr_history_fold rho before lr_history_empty) r Htheta Harrival) as Henvelope.
  unfold lr_state_envelope at 1 in Henvelope. rewrite Hcurrent in Henvelope.
  unfold lr_history_envelope. rewrite <- Henvelope. exact HprefixBound.
Qed.

Definition lr_packet_progress r time :=
  if Qle_bool (lr_request_finish r) time then lr_request_size r else 0.

Theorem lr_packet_progress_valid requests :
  lr_history_positive requests -> lr_history_fifo requests ->
  lr_progress_valid requests lr_packet_progress.
Proof.
  intros Hpositive Hfifo.
  assert (Hsize : forall r, In r requests -> 0 < lr_request_size r).
  { intros r Hin. apply Forall_forall with (x := r) in Hpositive; assumption. }
  split; [|split].
  - intros r Hin time. unfold lr_packet_progress.
    pose proof (Hsize r Hin). destruct (Qle_bool (lr_request_finish r) time); split; lra.
  - intros r Hin time. unfold lr_packet_progress.
    destruct (Qle_bool (lr_request_finish r) time) eqn:Hfinish.
    + intros _. apply Qle_bool_iff; exact Hfinish.
    + pose proof (Hsize r Hin); lra.
  - intros before r after Hrequests later Hin time Hpending. unfold lr_packet_progress.
    destruct (Qle_bool (lr_request_finish later) time) eqn:Hfinish; [|reflexivity].
    apply Qle_bool_iff in Hfinish.
    pose proof (Hfifo before r after Hrequests later Hin). exfalso; lra.
Qed.

Lemma lr_packet_service_interpretation requests time :
  lr_progress_served lr_packet_progress requests time == lr_history_served requests time.
Proof. induction requests; simpl; [reflexivity|]. rewrite IHrequests; reflexivity. Qed.

Fixpoint lr_period_chain rho periods : Prop :=
  match periods with
  | p :: ((q :: _) as rest) =>
      lr_busy_end rho (lr_period_block p) < lr_period_base q /\ lr_period_chain rho rest
  | _ => True
  end.

Lemma lr_period_chain_replace_last rho before p q :
  lr_period_base p = lr_period_base q ->
  lr_period_chain rho (before ++ [p]) -> lr_period_chain rho (before ++ [q]).
Proof.
  intros Hbase. induction before as [|first rest IH]; simpl; [auto|].
  destruct rest as [|second tail]; simpl in *.
  - rewrite Hbase; auto.
  - intros [Hgap Hrest]. split; [exact Hgap|apply IH, Hrest].
Qed.

Lemma lr_period_chain_append rho before p q :
  lr_period_chain rho (before ++ [p]) ->
  lr_busy_end rho (lr_period_block p) < lr_period_base q ->
  lr_period_chain rho (before ++ [p; q]).
Proof.
  induction before as [|first rest IH]; simpl; [auto|].
  destruct rest as [|second tail]; simpl in *.
  - intros [Hfirst _] Hlast. auto.
  - intros [Hfirst Hrest] Hlast. split; [exact Hfirst|apply IH; assumption].
Qed.

Definition lr_partition_state_chain rho state :=
  lr_period_chain rho (lr_state_periods state) /\
  (lr_period_current state = None -> lr_periods_completed state = []).

Lemma lr_history_step_chain rho state r :
  lr_partition_state_chain rho state -> lr_partition_state_chain rho (lr_history_step rho state r).
Proof.
  destruct state as [completed [active|]];
    unfold lr_partition_state_chain, lr_history_step, lr_state_periods; simpl.
  - intros [Hchain Hnone]. destruct (lr_period_continues rho active r) eqn:Hcontinue;
      simpl; split; try discriminate.
    + apply (lr_period_chain_replace_last rho completed active (lr_period_add active r));
        [reflexivity|exact Hchain].
    + rewrite <- app_assoc. apply lr_period_chain_append; [exact Hchain|].
      apply lr_period_restart_has_gap; exact Hcontinue.
  - intros [Hchain Hnone]. specialize (Hnone eq_refl); subst completed; simpl.
    split; [exact I|discriminate].
Qed.

Lemma lr_history_fold_chain rho requests state :
  lr_partition_state_chain rho state ->
  lr_partition_state_chain rho (lr_history_fold rho requests state).
Proof.
  revert state. induction requests; intros state H; simpl; [exact H|].
  apply IHrequests, lr_history_step_chain, H.
Qed.

Theorem lr_history_partition_chain rho requests :
  lr_period_chain rho (lr_history_partition rho requests).
Proof.
  unfold lr_history_partition.
  pose proof (lr_history_fold_chain rho requests lr_history_empty) as H.
  apply H. split; [exact I|reflexivity].
Qed.

Lemma lr_period_chain_tail rho p rest : lr_period_chain rho (p :: rest) -> lr_period_chain rho rest.
Proof. destruct rest; simpl; tauto. Qed.

Theorem lr_history_adjacent_period_gap rho requests before p q after :
  lr_history_partition rho requests = before ++ p :: q :: after ->
  lr_busy_end rho (lr_period_block p) < lr_period_base q.
Proof.
  intros Hparts. pose proof (lr_history_partition_chain rho requests) as Hchain.
  rewrite Hparts in Hchain. clear Hparts.
  induction before; simpl in Hchain; [tauto|].
  apply IHbefore. eapply lr_period_chain_tail; eauto.
Qed.

Theorem lr_period_demand_fails_after_end rho p time :
  0 < rho -> lr_virtual_busy_period rho p ->
  lr_history_positive (lr_period_requests p) ->
  lr_busy_end rho (lr_period_block p) < time ->
  lr_history_arrived (lr_period_requests p) time < rho * (time - lr_period_base p).
Proof.
  intros Hr Hvirtual Hpositive Htime.
  rewrite lr_history_all_arrived.
  - unfold lr_busy_end, lr_period_block in Htime; simpl in Htime.
    assert (Hcancel : rho * (lr_history_work (lr_period_requests p) / rho) ==
      lr_history_work (lr_period_requests p)) by (field; lra).
    nra.
  - intros r Hin.
    pose proof (lr_virtual_period_arrivals_before_end rho p Hr Hvirtual Hpositive r Hin). lra.
Qed.
