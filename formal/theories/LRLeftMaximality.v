(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Left-boundary argument for finite rational arrival traces. *)
From Stdlib Require Import QArith Qminmax Lqa Lists.List Bool.
From WcetProof Require Import LRService LRHistory LRBusyMaximality
  LRPartitionSeparation LRIntervalDemand.
Import ListNotations.
Local Open Scope Q_scope.

Lemma remaining_work_app base xs ys :
  lr_history_work (lr_requests_from base (xs ++ ys)) ==
  lr_history_work (lr_requests_from base xs) + lr_history_work (lr_requests_from base ys).
Proof. unfold lr_requests_from; rewrite filter_app, lr_history_work_app; reflexivity. Qed.

(* Starting inside a group cannot create a later virtual endpoint: work
   excluded before the new start compensates for shifting that start. *)
Theorem virtual_period_remaining_work rho p :
  0 < rho -> lr_virtual_busy_period rho p ->
  lr_history_positive (lr_period_requests p) ->
  forall c, lr_period_base p <= c -> c <= lr_busy_end rho (lr_period_block p) ->
    rho*(c-lr_period_base p) +
      lr_history_work (lr_requests_from c (lr_period_requests p)) <=
      lr_history_work (lr_period_requests p).
Proof.
  intros Hr Hv. induction Hv as [r|p r Hv IH Hcontinue]; intros Hp c Hb He.
  - unfold lr_period_start in *; simpl in *.
    unfold lr_requests_from; simpl.
    destruct (Qle_bool c (lr_request_arrival r)) eqn:E.
    + apply Qle_bool_iff in E. cbn [lr_history_work]; nra.
    + pose proof (lr_work_rate_bound rho (lr_request_arrival r)
        (lr_request_size r + 0) c Hr He). simpl; nra.
  - assert (Hparts := Hp). unfold lr_period_add, lr_history_positive in Hparts; simpl in Hparts.
    apply Forall_app in Hparts as [Hpp Hpr]. inversion Hpr; subst.
    destruct (Qlt_le_dec (lr_busy_end rho (lr_period_block p)) c) as [Hlate|Hearly].
    + assert (Hnone : lr_requests_from c (lr_period_requests (lr_period_add p r)) = []).
      { apply requests_from_none. intros q Hin.
        unfold lr_period_add in Hin; simpl in Hin. apply in_app_iff in Hin as [Hin|[<-|[]]].
        - pose proof (lr_virtual_period_arrivals_before_end rho p Hr Hv Hpp q Hin); lra.
        - unfold lr_period_continues in Hcontinue. apply Qle_bool_iff in Hcontinue; lra. }
      rewrite Hnone; simpl.
      pose proof (lr_work_rate_bound rho (lr_period_base (lr_period_add p r))
        (lr_history_work (lr_period_requests (lr_period_add p r))) c Hr He) as Hrate. cbn [lr_period_add lr_period_base lr_period_requests] in Hrate. lra.
    + specialize (IH Hpp c Hb Hearly).
      unfold lr_period_add; simpl. rewrite remaining_work_app, lr_history_work_app; simpl.
      unfold lr_requests_from in IH |- *; simpl.
      destruct (Qle_bool c (lr_request_arrival r)); cbn [lr_history_work]; lra.
Qed.

Definition period_arrival_valid rho p :=
  lr_virtual_busy_period rho p /\ lr_history_positive (lr_period_requests p) /\
  forall r, In r (lr_period_requests p) -> lr_period_base p <= lr_request_arrival r.

Lemma valid_period_end rho p :
  0 < rho -> period_arrival_valid rho p ->
  lr_period_base p <= lr_busy_end rho (lr_period_block p).
Proof.
  intros Hr [_ [Hp _]]. apply nonnegative_period_end; [exact Hr|].
  apply lr_history_work_nonnegative; exact Hp.
Qed.

Lemma chain_first_base_lower rho first rest :
  0 < rho -> period_chain rho (first::rest) ->
  Forall (period_arrival_valid rho) (first::rest) ->
  forall p, In p (first::rest) -> lr_period_base first <= lr_period_base p.
Proof.
  intros Hr [Hchain _] Hvalid p [<-|Hin]; [apply Qle_refl|].
  inversion Hvalid; subst.
  pose proof (valid_period_end rho first Hr H1).
  apply Forall_forall with (x:=p) in Hchain; [|exact Hin].
  unfold period_before in Hchain; lra.
Qed.

Lemma chain_first_arrival_lower rho first rest :
  0 < rho -> period_chain rho (first::rest) ->
  Forall (period_arrival_valid rho) (first::rest) ->
  forall r, In r (concat (map lr_period_requests (first::rest))) ->
    lr_period_base first <= lr_request_arrival r.
Proof.
  intros Hr Hchain Hvalid r Hin.
  apply in_concat in Hin as [rs [Hrs Hin]]. apply in_map_iff in Hrs as [p [<- Hp]].
  pose proof (chain_first_base_lower rho first rest Hr Hchain Hvalid p Hp).
  apply Forall_forall with (x:=p) in Hvalid; [|exact Hp].
  destruct Hvalid as [_ [_ Hlower]]. specialize (Hlower r Hin); lra.
Qed.

Lemma interval_demand_app requests later base t :
  lr_interval_demand (requests ++ later) base t ==
  lr_interval_demand requests base t + lr_interval_demand later base t.
Proof.
  unfold lr_interval_demand, lr_requests_from. rewrite filter_app, lr_history_arrived_app.
  reflexivity.
Qed.
Lemma interval_no_arrivals requests base t :
  (forall r, In r requests -> t < lr_request_arrival r) ->
  lr_interval_demand requests base t == 0.
Proof.
  intros H. apply busy_no_arrivals. intros r Hin.
  apply filter_In in Hin as [Hin _]. apply H; exact Hin.
Qed.
Lemma interval_demand_upper requests base t :
  lr_history_positive requests ->
  lr_interval_demand requests base t <= lr_history_work (lr_requests_from base requests).
Proof.
  intros H. apply busy_arrived_upper. unfold lr_history_positive in *.
  apply Forall_forall. intros r Hin. apply filter_In in Hin as [Hin _].
  apply Forall_forall with (x:=r) in H; assumption.
Qed.

Theorem separated_chain_left_failure rho periods p c :
  0 < rho -> period_chain rho periods -> Forall (period_arrival_valid rho) periods ->
  In p periods -> c < lr_period_base p ->
  exists t, c < t /\ t < lr_period_base p /\
    lr_interval_demand (concat (map lr_period_requests periods)) c t < rho*(t-c).
Proof.
  intros Hr. induction periods as [|first rest IH]; intros Hchain Hvalid Hin Hc;
    [contradiction|].
  pose proof (chain_first_base_lower rho first rest Hr Hchain Hvalid p Hin) as Hbasep.
  destruct (Qlt_le_dec c (lr_period_base first)) as [Hbefore|Hafter].
  - exists ((c+lr_period_base first)*(1#2)). split; [lra|]. split; [lra|].
    rewrite interval_no_arrivals.
    + nra.
    + intros r HrIn.
      pose proof (chain_first_arrival_lower rho first rest Hr Hchain Hvalid r HrIn). lra.
  - assert (Hpin : In p rest).
    { destruct Hin as [<-|Hin]; [exfalso; lra|exact Hin]. }
    destruct Hchain as [Hfollowing Hchainrest].
    inversion Hvalid as [|f rs Hfirst Hrest]; subst.
    destruct Hfirst as [Hv [Hp Hlower]].
    destruct (Qlt_le_dec (lr_busy_end rho (lr_period_block first)) c) as [Hpast|Hinside].
    + destruct (IH Hchainrest Hrest Hpin Hc) as [t [Hct [Htp Hfail]]].
      exists t; split; [exact Hct|]. split; [exact Htp|].
      simpl. rewrite interval_demand_app.
      assert (Hnone : lr_requests_from c (lr_period_requests first) = []).
      { apply requests_from_none. intros r HrIn.
        pose proof (lr_virtual_period_arrivals_before_end rho first Hr Hv Hp r HrIn); lra. }
      unfold lr_interval_demand at 1. rewrite Hnone; simpl. lra.
    + destruct rest as [|next rest]; [contradiction|].
      assert (Hgap : lr_busy_end rho (lr_period_block first) < lr_period_base next).
      { inversion Hfollowing; subst; assumption. }
      pose proof (chain_first_base_lower rho next rest Hr Hchainrest Hrest p Hpin) as Hnextp.
      set (t := (lr_busy_end rho (lr_period_block first)+lr_period_base next)*(1#2)).
      assert (Ht : lr_busy_end rho (lr_period_block first) < t /\ t < lr_period_base next)
        by (unfold t; split; lra).
      exists t; split; [lra|]. split; [lra|].
      change (lr_interval_demand
        (lr_period_requests first ++ concat (map lr_period_requests (next::rest))) c t < rho*(t-c)).
      rewrite interval_demand_app.
      rewrite (interval_no_arrivals (concat (map lr_period_requests (next::rest))) c t).
      * pose proof (interval_demand_upper (lr_period_requests first) c t Hp) as Hupper.
        pose proof (virtual_period_remaining_work rho first Hr Hv Hp c Hafter Hinside) as Hremaining.
        assert (Hidentity : rho*(lr_busy_end rho (lr_period_block first)-lr_period_base first) ==
          lr_history_work (lr_period_requests first)).
        { unfold lr_busy_end, lr_period_block; simpl. field; lra. }
        nra.
      * intros r HrIn.
        pose proof (chain_first_arrival_lower rho next rest Hr Hchainrest Hrest r HrIn). lra.
Qed.

Theorem computed_partition_left_maximal rho requests p :
  0 < rho -> lr_history_positive requests -> lr_history_arrival_ordered requests ->
  In p (lr_history_partition rho requests) ->
  forall c, c < lr_period_base p ->
    exists t, c < t /\ t < lr_period_base p /\
      lr_interval_demand requests c t < rho*(t-c).
Proof.
  intros Hr Hp Ho Hin c Hc.
  assert (Hv : Forall (period_arrival_valid rho) (lr_history_partition rho requests)).
  { apply Forall_forall. intros q Hq.
    pose proof (lr_history_partition_virtual rho requests) as Hvirtual.
    apply Forall_forall with (x:=q) in Hvirtual; [|exact Hq].
    split; [exact Hvirtual|]. split.
    - destruct (lr_history_period_segment rho requests q Hq) as [b [a E]].
      eapply lr_history_positive_segment. rewrite <- E; exact Hp.
    - intros r HrIn.
      exact (proj1 (proj1 (lr_history_partition_busy_conditions rho requests Hr Hp Ho q Hq) r HrIn)). }
  pose proof (separated_chain_left_failure rho (lr_history_partition rho requests) p c Hr
    (computed_partition_separated rho requests Hr Hp) Hv Hin Hc) as H.
  rewrite lr_history_partition_exact in H. exact H.
Qed.
Print Assumptions virtual_period_remaining_work.
Print Assumptions computed_partition_left_maximal.

Definition lr_arrival_busy rho requests start finish :=
  start <= finish /\ forall t, start <= t -> t <= finish ->
    rho*(t-start) <= lr_interval_demand requests start t.
Definition lr_arrival_maximal rho requests start finish :=
  lr_arrival_busy rho requests start finish /\
  forall earlier later, earlier <= start -> finish <= later ->
    lr_arrival_busy rho requests earlier later -> earlier == start /\ later == finish.

Lemma requests_from_equiv x y requests :
  x == y -> lr_requests_from x requests = lr_requests_from y requests.
Proof.
  intros H. induction requests as [|r rest IH]; [reflexivity|].
  unfold lr_requests_from in *; simpl.
  assert (E : Qle_bool x (lr_request_arrival r) = Qle_bool y (lr_request_arrival r)).
  { destruct (Qle_bool x (lr_request_arrival r)) eqn:Ex;
    destruct (Qle_bool y (lr_request_arrival r)) eqn:Ey; try reflexivity.
    - apply Qle_bool_iff in Ex. assert (Qle_bool y (lr_request_arrival r) = true)
        by (apply Qle_bool_iff; lra). congruence.
    - apply Qle_bool_iff in Ey. assert (Qle_bool x (lr_request_arrival r) = true)
        by (apply Qle_bool_iff; lra). congruence. }
  rewrite E, IH. reflexivity.
Qed.

Theorem computed_partition_maximal_interval rho requests before p after :
  0 < rho -> lr_history_positive requests -> lr_history_arrival_ordered requests ->
  lr_history_partition rho requests = before ++ p :: after ->
  lr_arrival_maximal rho requests (lr_period_base p)
    (lr_busy_end rho (lr_period_block p)).
Proof.
  intros Hr Hp Ho E.
  assert (Hin : In p (lr_history_partition rho requests)).
  { rewrite E; apply in_or_app; right; simpl; auto. }
  assert (Hwork : 0 <= lr_history_work (lr_period_requests p)).
  { apply lr_history_work_nonnegative.
    destruct (lr_history_period_segment rho requests p Hin) as [b [a Es]].
    eapply lr_history_positive_segment. rewrite <- Es; exact Hp. }
  pose proof (nonnegative_period_end rho p Hr Hwork) as Hnonempty.
  destruct (computed_partition_full_trace_right_maximal rho requests before p after Hr Hp Ho E)
    as [Hbusy Hright].
  split; [split; assumption|]. intros earlier later Hearlier Hlater [Hrange Hcandidate].
  assert (Hstart : earlier == lr_period_base p).
  { destruct (Qlt_le_dec earlier (lr_period_base p)) as [Hstrict|Hsame]; [|lra].
    destruct (computed_partition_left_maximal rho requests p Hr Hp Ho Hin earlier Hstrict)
      as [t [Hct [Htb Hfail]]].
    specialize (Hcandidate t ltac:(lra) ltac:(lra)). exfalso; lra. }
  split; [exact Hstart|].
  destruct (Qlt_le_dec (lr_busy_end rho (lr_period_block p)) later) as [Hstrict|Hsame]; [|lra].
  destruct (Hright later Hstrict) as [t [Het [Htl Hfail]]].
  specialize (Hcandidate t ltac:(lra) Htl).
  unfold lr_interval_demand in Hcandidate.
  rewrite (requests_from_equiv earlier (lr_period_base p) requests Hstart) in Hcandidate.
  change (rho*(t-earlier) <= lr_interval_demand requests (lr_period_base p) t) in Hcandidate.
  exfalso; nra.
Qed.
Print Assumptions computed_partition_maximal_interval.
