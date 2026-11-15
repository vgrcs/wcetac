(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Exact ordered ownership of computed discrete busy intervals. *)
From Stdlib Require Import QArith Qround Lqa Lia Lists.List.
From WcetProof Require Import LRService LRHistory LRIntervalDemand
  LRPartitionSeparation LRLeftMaximality LRCycleBusy.
Import ListNotations.
Local Open Scope Q_scope.

Lemma unit_period_arrival_margin rho p :
  0 < rho -> rho <= 1 -> lr_virtual_busy_period rho p ->
  (forall r, In r (lr_period_requests p) -> 1 <= lr_request_size r) ->
  forall r, In r (lr_period_requests p) ->
    lr_request_arrival r + 1 <= lr_busy_end rho (lr_period_block p).
Proof.
  intros Hr Hrate Hv. induction Hv as [first|p next Hv IH Hcontinue]; intros Hsizes r Hin.
  - simpl in Hin. destruct Hin as [<-|[]].
    pose proof (unit_period_full_cycle rho (lr_period_start first) Hr Hrate
      (LRBusyStart rho first) Hsizes). exact H.
  - assert (Hsize : 1 <= lr_request_size next).
    { apply Hsizes. unfold lr_period_add; simpl. apply in_or_app; right; simpl; auto. }
    assert (Hduration : 1 <= lr_request_size next/rho).
    { assert (rho*(lr_request_size next/rho) == lr_request_size next) by (field; lra). nra. }
    unfold lr_period_add in Hin; simpl in Hin. apply in_app_or in Hin.
    rewrite lr_period_add_end.
    destruct Hin as [Hold|[<-|[]]].
    + specialize (IH ltac:(intros q Hq; apply Hsizes; unfold lr_period_add; simpl;
        apply in_or_app; left; exact Hq) r Hold). lra.
    + unfold lr_period_continues in Hcontinue. apply Qle_bool_iff in Hcontinue. lra.
Qed.

Theorem computed_cycle_exact_owner rho requests before p after base :
  0 < rho -> rho <= 1 -> lr_history_positive requests ->
  lr_history_arrival_ordered requests -> lr_integer_arrivals requests ->
  (forall r, In r requests -> 1 <= lr_request_size r) ->
  lr_history_partition rho requests = before ++ p :: after ->
  lr_period_base p == inject_Z base ->
  lr_requests_between (inject_Z base)
    (inject_Z (Qfloor (lr_busy_end rho (lr_period_block p))-1)) requests =
    lr_period_requests p.
Proof.
  intros Hr Hrate Hp Ho Hi Hsizes E Hbase.
  assert (Hin : In p (lr_history_partition rho requests)).
  { rewrite E; apply in_or_app; right; simpl; auto. }
  assert (Hmember : forall r, In r (lr_period_requests p) -> In r requests).
  { intros r Hlocal. destruct (lr_history_period_segment rho requests p Hin) as [b [a Es]].
    rewrite Es. apply in_or_app; right; apply in_or_app; left; exact Hlocal. }
  pose proof (lr_history_partition_virtual rho requests) as Hv.
  apply Forall_forall with (x:=p) in Hv; [|exact Hin].
  set (last := (Qfloor (lr_busy_end rho (lr_period_block p))-1)%Z).
  assert (Hlast : inject_Z last <= lr_busy_end rho (lr_period_block p)).
  { pose proof (Qfloor_le (lr_busy_end rho (lr_period_block p))) as H.
    assert (inject_Z last <= inject_Z (Qfloor (lr_busy_end rho (lr_period_block p))))
      by (rewrite <- Zle_Qle; unfold last; lia). lra. }
  unfold lr_requests_between.
  rewrite <- (requests_from_equiv (lr_period_base p) (inject_Z base) requests Hbase).
  rewrite (computed_partition_full_trace_cutoff rho requests before p after Hr Hp Ho E).
  rewrite filter_app, requests_until_all.
  - rewrite requests_until_none; [apply app_nil_r|].
    intros r Hrin. apply in_concat in Hrin as [rs [Hrs Hrin]].
    apply in_map_iff in Hrs as [q [<- Hq]].
    pose proof (computed_partition_later_gap rho requests before p after q Hr Hp E Hq) as Hgap.
    assert (Hqin : In q (lr_history_partition rho requests)).
    { rewrite E; apply in_or_app; right; simpl; right; exact Hq. }
    pose proof (lr_history_partition_busy_conditions rho requests Hr Hp Ho q Hqin) as [Hb _].
    specialize (Hb r Hrin). unfold period_before in Hgap. lra.
  - intros r Hrin.
    pose proof (unit_period_arrival_margin rho p Hr Hrate Hv
      ltac:(intros q Hq; apply Hsizes, Hmember; exact Hq) r Hrin) as Hmargin.
    destruct (Hi r (Hmember r Hrin)) as [a Ha].
    rewrite Ha in Hmargin |- *.
    assert (Hrounded : (a+1 <= Qfloor (lr_busy_end rho (lr_period_block p)))%Z).
    { assert (Hq : inject_Z (a+1) <= lr_busy_end rho (lr_period_block p)).
      { rewrite inject_Z_plus. exact Hmargin. }
      pose proof (Qfloor_resp_le _ _ Hq) as H. rewrite Qfloor_Z in H. exact H. }
    rewrite <- Zle_Qle. unfold last; lia.
Qed.
Print Assumptions computed_cycle_exact_owner.
