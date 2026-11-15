(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Interpret a computed group's arrival cutoff against the FULL trace.
   Rational time, inclusive arrival endpoint; no service/departure assumptions.
   This establishes exact cutoff ownership and full-trace right-maximality,
   not maximality against all possible earlier left endpoints. *)
From Stdlib Require Import QArith Qminmax Lqa Lists.List Bool.
From WcetProof Require Import LRService LRHistory LRBusyMaximality LRPartitionSeparation.
Import ListNotations.
Local Open Scope Q_scope.

Definition lr_requests_from base requests :=
  filter (fun r => Qle_bool base (lr_request_arrival r)) requests.
Definition lr_interval_demand requests base t :=
  lr_history_arrived (lr_requests_from base requests) t.

Lemma period_chain_prefix_gap rho before p after :
  period_chain rho (before ++ p :: after) ->
  forall q, In q before -> period_before rho q p.
Proof.
  induction before as [|first rest IH]; simpl; intros H q Hin; [contradiction|].
  destruct H as [Hlater Hrest]. destruct Hin as [<-|Hin].
  - apply Forall_forall with (x:=p) in Hlater; [exact Hlater|].
    apply in_or_app; right; simpl; auto.
  - eapply IH; eauto.
Qed.

Lemma requests_from_none base requests :
  (forall r, In r requests -> lr_request_arrival r < base) ->
  lr_requests_from base requests = [].
Proof.
  induction requests as [|r rest IH]; simpl; intros H; [reflexivity|].
  unfold lr_requests_from in *; simpl.
  assert (E : Qle_bool base (lr_request_arrival r) = false).
  { pose proof (H r (or_introl eq_refl)).
    destruct (Qle_bool base (lr_request_arrival r)) eqn:E; [|reflexivity].
    apply Qle_bool_iff in E. exfalso; lra. }
  rewrite E, IH; [reflexivity|]. intros q Hq. apply H; right; exact Hq.
Qed.
Lemma requests_from_all base requests :
  (forall r, In r requests -> base <= lr_request_arrival r) ->
  lr_requests_from base requests = requests.
Proof.
  induction requests as [|r rest IH]; simpl; intros H; [reflexivity|].
  unfold lr_requests_from in *; simpl.
  assert (E : Qle_bool base (lr_request_arrival r) = true).
  { apply Qle_bool_iff, H; left; reflexivity. }
  rewrite E, IH; [reflexivity|]. intros q Hq. apply H; right; exact Hq.
Qed.

Theorem computed_partition_full_trace_cutoff rho requests before p after :
  0 < rho -> lr_history_positive requests -> lr_history_arrival_ordered requests ->
  lr_history_partition rho requests = before ++ p :: after ->
  lr_requests_from (lr_period_base p) requests =
    lr_period_requests p ++ concat (map lr_period_requests after).
Proof.
  intros Hr Hp Ho E.
  pose proof (computed_partition_separated rho requests Hr Hp) as Hchain.
  rewrite E in Hchain.
  pose proof (lr_history_partition_busy_conditions rho requests Hr Hp Ho) as Hbounds.
  assert (Hprior : lr_requests_from (lr_period_base p)
    (concat (map lr_period_requests before)) = []).
  { apply requests_from_none. intros r Hin.
    apply in_concat in Hin as [rs [Hrs Hin]]. apply in_map_iff in Hrs as [q [<- Hq]].
    pose proof (period_chain_prefix_gap rho before p after Hchain q Hq) as Hgap.
    assert (Hqin : In q (lr_history_partition rho requests)).
    { rewrite E; apply in_or_app; left; exact Hq. }
    destruct (Hbounds q Hqin) as [Hb _]. specialize (Hb r Hin).
    unfold period_before in Hgap. lra. }
  assert (Hfollowing : lr_requests_from (lr_period_base p)
    (lr_period_requests p ++ concat (map lr_period_requests after)) =
    lr_period_requests p ++ concat (map lr_period_requests after)).
  { apply requests_from_all. intros r Hin. apply in_app_iff in Hin as [Hin|Hin].
    - apply (proj1 (Hbounds p ltac:(rewrite E; apply in_or_app; right; simpl; auto)) r) in Hin.
      tauto.
    - apply in_concat in Hin as [rs [Hrs Hin]]. apply in_map_iff in Hrs as [q [<- Hq]].
      assert (Hpin : In p (lr_history_partition rho requests)).
      { rewrite E; apply in_or_app; right; simpl; auto. }
      assert (Hqin : In q (lr_history_partition rho requests)).
      { rewrite E; apply in_or_app; right; simpl; right; exact Hq. }
      pose proof (computed_partition_later_gap rho requests before p after q Hr Hp E Hq) as Hgap.
      destruct (Hbounds q Hqin) as [Hb _]. specialize (Hb r Hin).
      assert (Hwork : 0 <= lr_history_work (lr_period_requests p)).
      { apply lr_history_work_nonnegative.
        destruct (lr_history_period_segment rho requests p Hpin) as [b [a Es]].
        eapply lr_history_positive_segment. rewrite <- Es; exact Hp. }
      pose proof (nonnegative_period_end rho p Hr Hwork).
      unfold period_before in Hgap. lra. }
  assert (Hrequests : requests = concat (map lr_period_requests before) ++
      (lr_period_requests p ++ concat (map lr_period_requests after))).
  { rewrite <- (lr_history_partition_exact rho requests), E, map_app, concat_app.
    reflexivity. }
  rewrite Hrequests. unfold lr_requests_from in *. rewrite filter_app, Hprior, Hfollowing.
  reflexivity.
Qed.

Theorem computed_partition_full_trace_right_maximal rho requests before p after :
  0 < rho -> lr_history_positive requests -> lr_history_arrival_ordered requests ->
  lr_history_partition rho requests = before ++ p :: after ->
  lr_right_maximal rho (lr_period_base p)
    (lr_busy_end rho (lr_period_block p))
    (lr_interval_demand requests (lr_period_base p)).
Proof.
  intros Hr Hp Ho E. unfold lr_interval_demand.
  rewrite (computed_partition_full_trace_cutoff rho requests before p after Hr Hp Ho E).
  exact (computed_partition_right_maximal rho requests before p after Hr Hp Ho E).
Qed.
Definition lr_requests_between base endpoint requests :=
  filter (fun r => Qle_bool (lr_request_arrival r) endpoint)
    (lr_requests_from base requests).

Lemma requests_until_all endpoint requests :
  (forall r, In r requests -> lr_request_arrival r <= endpoint) ->
  filter (fun r => Qle_bool (lr_request_arrival r) endpoint) requests = requests.
Proof.
  induction requests as [|r rest IH]; simpl; intros H; [reflexivity|].
  assert (E : Qle_bool (lr_request_arrival r) endpoint = true).
  { apply Qle_bool_iff, H; left; reflexivity. }
  rewrite E, IH; [reflexivity|]. intros q Hq. apply H; right; exact Hq.
Qed.
Lemma requests_until_none endpoint requests :
  (forall r, In r requests -> endpoint < lr_request_arrival r) ->
  filter (fun r => Qle_bool (lr_request_arrival r) endpoint) requests = [].
Proof.
  induction requests as [|r rest IH]; simpl; intros H; [reflexivity|].
  assert (E : Qle_bool (lr_request_arrival r) endpoint = false).
  { pose proof (H r (or_introl eq_refl)).
    destruct (Qle_bool (lr_request_arrival r) endpoint) eqn:E; [|reflexivity].
    apply Qle_bool_iff in E. exfalso; lra. }
  rewrite E, IH; [reflexivity|]. intros q Hq. apply H; right; exact Hq.
Qed.

Theorem computed_partition_exact_interval_owner rho requests before p after :
  0 < rho -> lr_history_positive requests -> lr_history_arrival_ordered requests ->
  lr_history_partition rho requests = before ++ p :: after ->
  lr_requests_between (lr_period_base p)
    (lr_busy_end rho (lr_period_block p)) requests = lr_period_requests p.
Proof.
  intros Hr Hp Ho E. unfold lr_requests_between.
  rewrite (computed_partition_full_trace_cutoff rho requests before p after Hr Hp Ho E).
  rewrite filter_app.
  pose proof (lr_history_partition_busy_conditions rho requests Hr Hp Ho) as Hbounds.
  rewrite requests_until_all.
  - rewrite requests_until_none; [apply app_nil_r|].
    intros r Hin. apply in_concat in Hin as [rs [Hrs Hin]].
    apply in_map_iff in Hrs as [q [<- Hq]].
    pose proof (computed_partition_later_gap rho requests before p after q Hr Hp E Hq) as Hgap.
    assert (Hqin : In q (lr_history_partition rho requests)).
    { rewrite E; apply in_or_app; right; simpl; right; exact Hq. }
    destruct (Hbounds q Hqin) as [Hb _]. specialize (Hb r Hin).
    unfold period_before in Hgap. lra.
  - intros r Hin.
    assert (Hpin : In p (lr_history_partition rho requests)).
    { rewrite E; apply in_or_app; right; simpl; auto. }
    exact (proj2 (proj1 (Hbounds p Hpin) r Hin)).
Qed.

Print Assumptions computed_partition_full_trace_cutoff.
Print Assumptions computed_partition_full_trace_right_maximal.

Print Assumptions computed_partition_exact_interval_owner.
