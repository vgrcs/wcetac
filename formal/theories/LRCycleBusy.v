(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Arrival demand at integer cycles versus the rational busy condition.
   Arrivals are counted at their timestamp. A cycle t ends at boundary t+1. *)
From Stdlib Require Import QArith Qminmax Qround Lqa Lia Lists.List.
From WcetProof Require Import LRHistory LRService LRIntervalDemand LRLeftMaximality.
Import ListNotations.
Local Open Scope Q_scope.

Definition lr_integer_arrivals requests :=
  forall r, In r requests -> exists a : Z, lr_request_arrival r == inject_Z a.

Lemma integer_arrival_test r tick time :
  (exists a : Z, lr_request_arrival r == inject_Z a) ->
  inject_Z tick <= time -> time < inject_Z (tick+1) ->
  Qle_bool (lr_request_arrival r) time =
    Qle_bool (lr_request_arrival r) (inject_Z tick).
Proof.
  intros [a Ha] Hlo Hhi.
  destruct (Qle_bool (lr_request_arrival r) time) eqn:Et;
    destruct (Qle_bool (lr_request_arrival r) (inject_Z tick)) eqn:Ek;
    try reflexivity.
  - apply Qle_bool_iff in Et.
    assert (Hat : (a < tick+1)%Z).
    { rewrite Zlt_Qlt. rewrite <- Ha. lra. }
    assert (E : Qle_bool (lr_request_arrival r) (inject_Z tick) = true).
    { apply Qle_bool_iff. rewrite Ha, <- Zle_Qle. lia. }
    congruence.
  - apply Qle_bool_iff in Ek.
    assert (E : Qle_bool (lr_request_arrival r) time = true)
      by (apply Qle_bool_iff; lra). congruence.
Qed.

Lemma integer_arrivals_constant requests tick time :
  lr_integer_arrivals requests ->
  inject_Z tick <= time -> time < inject_Z (tick+1) ->
  lr_history_arrived requests time == lr_history_arrived requests (inject_Z tick).
Proof.
  intros Hi Hl Hu. induction requests as [|r rest IH]; simpl; [reflexivity|].
  rewrite (integer_arrival_test r tick time (Hi r (or_introl eq_refl)) Hl Hu).
  rewrite IH; [reflexivity|]. intros q Hq. apply Hi; right; exact Hq.
Qed.

Lemma integer_interval_constant requests base tick time :
  lr_integer_arrivals requests ->
  inject_Z tick <= time -> time < inject_Z (tick+1) ->
  lr_interval_demand requests base time ==
    lr_interval_demand requests base (inject_Z tick).
Proof.
  intros Hi Hl Hu. apply integer_arrivals_constant; try assumption.
  intros r Hin. apply Hi. unfold lr_requests_from in Hin.
  apply filter_In in Hin; tauto.
Qed.

(* Closed cycles [lo,hi], with requests available at each cycle's start. *)
Definition lr_cycle_busy rho requests (lo hi : Z) :=
  (lo <= hi)%Z /\ forall tick, (lo <= tick <= hi)%Z ->
    rho * (inject_Z (tick-lo+1)) <=
      lr_interval_demand requests (inject_Z lo) (inject_Z tick).

(* Half-open real interval: its right boundary is the end of the last cycle.
   This convention avoids counting an arrival at the next cycle too early. *)
Definition lr_cycle_span_busy rho requests (lo hi : Z) :=
  (lo <= hi)%Z /\ forall t,
    inject_Z lo <= t -> t < inject_Z (hi+1) ->
    rho * (t-inject_Z lo) <= lr_interval_demand requests (inject_Z lo) t.

Lemma cycle_integer_difference tick lo :
  inject_Z (tick-lo+1) == inject_Z (tick+1) - inject_Z lo.
Proof.
  replace (tick-lo+1)%Z with ((tick+1)+ -lo)%Z by lia.
  rewrite inject_Z_plus, inject_Z_opp. reflexivity.
Qed.

Theorem cycle_busy_iff_span rho requests lo hi :
  0 < rho -> lr_integer_arrivals requests ->
  (lr_cycle_busy rho requests lo hi <-> lr_cycle_span_busy rho requests lo hi).
Proof.
  intros Hr Hi. split.
  - intros [Hrange Hbusy]. split; [exact Hrange|]. intros t Hlo Hhi.
    set (tick := Qfloor t).
    assert (Hlower : inject_Z tick <= t) by apply Qfloor_le.
    assert (Hupper : t < inject_Z (tick+1)) by apply Qlt_floor.
    assert (Hbounds : (lo <= tick <= hi)%Z).
    { split.
      - pose proof (Qfloor_resp_le _ _ Hlo) as H. rewrite Qfloor_Z in H. exact H.
      - assert (inject_Z tick < inject_Z (hi+1)) by lra.
        rewrite <- Zlt_Qlt in H. lia. }
    specialize (Hbusy tick Hbounds). rewrite cycle_integer_difference in Hbusy.
    rewrite (integer_interval_constant requests (inject_Z lo) tick t Hi Hlower Hupper).
    nra.
  - intros [Hrange Hbusy]. split; [exact Hrange|]. intros tick Hbounds.
    rewrite cycle_integer_difference.
    set (d := lr_interval_demand requests (inject_Z lo) (inject_Z tick)).
    destruct (Qlt_le_dec d (rho*(inject_Z (tick+1)-inject_Z lo))) as [Hbad|Hgood];
      [|exact Hgood].
    set (threshold := inject_Z lo + d/rho).
    assert (Hidentity : rho*(threshold-inject_Z lo) == d)
      by (unfold threshold; field; lra).
    assert (Htend : threshold < inject_Z (tick+1)) by nra.
    set (lower := Qmax (inject_Z tick) threshold).
    set (t := (lower + inject_Z (tick+1))*(1#2)).
    assert (Hticknext : inject_Z tick < inject_Z (tick+1)).
    { rewrite <- Zlt_Qlt. lia. }
    assert (Hlower : lower < inject_Z (tick+1)).
    { unfold lower. apply Q.max_lub_lt; assumption. }
    pose proof (Q.le_max_l (inject_Z tick) threshold) as Htk.
    pose proof (Q.le_max_r (inject_Z tick) threshold) as Hth.
    change (inject_Z tick <= lower) in Htk.
    change (threshold <= lower) in Hth.
    assert (Htime : inject_Z tick <= t /\ t < inject_Z (tick+1) /\ threshold < t)
      by (unfold t; repeat split; lra).
    assert (Hlotick : inject_Z lo <= inject_Z tick) by (rewrite <- Zle_Qle; lia).
    assert (Htickhi : inject_Z (tick+1) <= inject_Z (hi+1))
      by (rewrite <- Zle_Qle; lia).
    specialize (Hbusy t ltac:(lra) ltac:(lra)).
    rewrite (integer_interval_constant requests (inject_Z lo) tick t Hi
      (proj1 Htime) (proj1 (proj2 Htime))) in Hbusy.
    change (rho*(t-inject_Z lo) <= d) in Hbusy. exfalso; nra.
Qed.
Print Assumptions cycle_busy_iff_span.

Definition lr_cycle_maximal rho requests lo hi :=
  lr_cycle_busy rho requests lo hi /\
  forall earlier later, (earlier <= lo)%Z -> (hi <= later)%Z ->
    lr_cycle_busy rho requests earlier later -> earlier = lo /\ later = hi.

(* A period must contain at least one full service cycle. This follows, for
   the paper's unit convention, from positive integral sizes and rho <= 1;
   it is kept explicit here rather than imposed on the rational LR model. *)
Theorem computed_period_cycle_maximal rho requests before p after base :
  0 < rho -> lr_history_positive requests -> lr_history_arrival_ordered requests ->
  lr_integer_arrivals requests ->
  lr_history_partition rho requests = before ++ p :: after ->
  lr_period_base p == inject_Z base ->
  inject_Z (base+1) <= lr_busy_end rho (lr_period_block p) ->
  lr_cycle_maximal rho requests base
    (Qfloor (lr_busy_end rho (lr_period_block p))-1)%Z.
Proof.
  intros Hr Hp Ho Hi E Hbase Hfull.
  set (endpoint := lr_busy_end rho (lr_period_block p)).
  set (last := (Qfloor endpoint-1)%Z).
  assert (Hrange : (base <= last)%Z).
  { pose proof (Qfloor_resp_le _ _ Hfull) as H. rewrite Qfloor_Z in H.
    unfold last, endpoint; lia. }
  pose proof (computed_partition_maximal_interval rho requests before p after Hr Hp Ho E)
    as [[Hnonempty Hbusy] Hmax].
  assert (Hours : lr_cycle_busy rho requests base last).
  { apply (proj2 (cycle_busy_iff_span rho requests base last Hr Hi)).
    split; [exact Hrange|]. intros t Hlo Hhi.
    assert (Hfloor : inject_Z (last+1) <= endpoint).
    { unfold last. replace (Qfloor endpoint-1+1)%Z with (Qfloor endpoint) by lia.
      apply Qfloor_le. }
    specialize (Hbusy t ltac:(lra) ltac:(unfold endpoint in *; lra)).
    unfold lr_interval_demand in Hbusy |- *.
    rewrite (requests_from_equiv (lr_period_base p) (inject_Z base) requests Hbase) in Hbusy.
    rewrite Hbase in Hbusy; exact Hbusy. }
  split; [exact Hours|]. intros earlier later Hearlier Hlater Hcandidate.
  destruct (proj1 (cycle_busy_iff_span rho requests earlier later Hr Hi) Hcandidate)
    as [Hcrange Hspan].
  assert (Hin : In p (lr_history_partition rho requests)).
  { rewrite E; apply in_or_app; right; simpl; auto. }
  assert (Hspanend : inject_Z base < inject_Z (later+1)).
  { rewrite <- Zlt_Qlt. lia. }
  assert (Hstart : earlier = base).
  { destruct (Z.eq_dec earlier base); [assumption|].
    assert (Hstrict : inject_Z earlier < lr_period_base p).
    { rewrite Hbase, <- Zlt_Qlt. lia. }
    destruct (computed_partition_left_maximal rho requests p Hr Hp Ho Hin
      (inject_Z earlier) Hstrict) as [t [Hct [Htb Hfail]]].
    specialize (Hspan t ltac:(lra) ltac:(lra)). exfalso; lra. }
  subst earlier. split; [reflexivity|].
  destruct (Z.eq_dec later last); [assumption|].
  assert (Hend : endpoint < inject_Z (later+1)).
  { pose proof (Qlt_floor endpoint) as H.
    assert (Hle : inject_Z (Qfloor endpoint+1) <= inject_Z (later+1)).
    { rewrite <- Zle_Qle. unfold last in Hlater, n. lia. } lra. }
  pose proof (computed_partition_full_trace_right_maximal rho requests before p after
    Hr Hp Ho E) as [_ Hright].
  set (mid := (endpoint + inject_Z (later+1))*(1#2)).
  destruct (Hright mid ltac:(unfold mid, endpoint in *; lra))
    as [t [Het [Htm Hfail]]].
  specialize (Hspan t ltac:(unfold endpoint in *; lra) ltac:(unfold mid in *; lra)).
  unfold lr_interval_demand in Hfail.
  rewrite (requests_from_equiv (lr_period_base p) (inject_Z base) requests Hbase) in Hfail.
  change (lr_interval_demand requests (inject_Z base) t < rho*(t-lr_period_base p)) in Hfail.
  exfalso; nra.
Qed.
Print Assumptions computed_period_cycle_maximal.

Lemma unit_period_full_cycle rho p :
  0 < rho -> rho <= 1 -> lr_virtual_busy_period rho p ->
  (forall r, In r (lr_period_requests p) -> 1 <= lr_request_size r) ->
  lr_period_base p + 1 <= lr_busy_end rho (lr_period_block p).
Proof.
  intros Hr Hrate Hv Hsizes.
  destruct (lr_virtual_period_first_request rho p Hv) as [first [rest [E Hfirst]]].
  assert (Hsize : 1 <= lr_request_size first) by (apply Hsizes; rewrite E; simpl; auto).
  assert (Hrest : 0 <= lr_history_work rest).
  { apply lr_history_work_nonnegative. apply Forall_forall.
    intros r Hin. assert (1 <= lr_request_size r).
    { apply Hsizes. rewrite E; right; exact Hin. } lra. }
  assert (Hwork : 1 <= lr_history_work (lr_period_requests p)) by (rewrite E; simpl; lra).
  assert (Hidentity : rho*(lr_history_work (lr_period_requests p)/rho) ==
    lr_history_work (lr_period_requests p)) by (field; lra).
  unfold lr_busy_end, lr_period_block; simpl. nra.
Qed.

Theorem computed_unit_period_cycle_maximal rho requests before p after base :
  0 < rho -> rho <= 1 -> lr_history_positive requests ->
  lr_history_arrival_ordered requests -> lr_integer_arrivals requests ->
  (forall r, In r requests -> 1 <= lr_request_size r) ->
  lr_history_partition rho requests = before ++ p :: after ->
  lr_period_base p == inject_Z base ->
  lr_cycle_maximal rho requests base
    (Qfloor (lr_busy_end rho (lr_period_block p))-1)%Z.
Proof.
  intros Hr Hrate Hp Ho Hi Hsizes E Hbase.
  apply computed_period_cycle_maximal with (before := before) (after := after) (p := p);
    try assumption.
  assert (Hin : In p (lr_history_partition rho requests)).
  { rewrite E; apply in_or_app; right; simpl; auto. }
  pose proof (lr_history_partition_virtual rho requests) as Hv.
  apply Forall_forall with (x := p) in Hv; [|exact Hin].
  assert (Hlocal : forall r, In r (lr_period_requests p) -> 1 <= lr_request_size r).
  { intros r HrIn. apply Hsizes.
    destruct (lr_history_period_segment rho requests p Hin) as [b [a Es]].
    rewrite Es. apply in_or_app; right. apply in_or_app; left; exact HrIn. }
  pose proof (unit_period_full_cycle rho p Hr Hrate Hv Hlocal) as H.
  rewrite inject_Z_plus. change (inject_Z base + 1 <= lr_busy_end rho (lr_period_block p)).
  rewrite <- Hbase. exact H.
Qed.
Print Assumptions computed_unit_period_cycle_maximal.
