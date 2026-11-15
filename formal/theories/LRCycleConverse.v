(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Converse correspondence: arbitrary maximal discrete busy intervals are
   computed owners. Integer-cycle demand is additive at a cycle boundary. *)
From Stdlib Require Import List ZArith Lia QArith Qround Lqa.
From WcetProof Require Import LRHistory LRIntervalDemand LRLeftMaximality
  LRCycleBusy LRCycleOwnership LRService.
Import ListNotations.
Local Open Scope Q_scope.

Lemma cycle_integer_le_test x y :
  Qle_bool (inject_Z x) (inject_Z y) = Z.leb x y.
Proof.
  destruct (Z.leb x y) eqn:E.
  - apply Qle_bool_iff. rewrite <- Zle_Qle. apply Z.leb_le; exact E.
  - destruct (Qle_bool _ _) eqn:H; [|reflexivity].
    apply Qle_bool_iff in H. rewrite <- Zle_Qle in H.
    apply Z.leb_gt in E. lia.
Qed.
Lemma cycle_demand_cons r rest lo hi :
  lr_interval_demand (r::rest) lo hi ==
    (if Qle_bool lo (lr_request_arrival r) && Qle_bool (lr_request_arrival r) hi
     then lr_request_size r else 0) + lr_interval_demand rest lo hi.
Proof.
  unfold lr_interval_demand, lr_requests_from; simpl.
  destruct (Qle_bool lo (lr_request_arrival r)); simpl;
    [destruct (Qle_bool (lr_request_arrival r) hi)|]; ring.
Qed.

Lemma cycle_demand_split requests lo cut hi :
  lr_integer_arrivals requests -> (lo < cut <= hi)%Z ->
  lr_interval_demand requests (inject_Z lo) (inject_Z hi) ==
    lr_interval_demand requests (inject_Z lo) (inject_Z (cut-1)) +
    lr_interval_demand requests (inject_Z cut) (inject_Z hi).
Proof.
  intros Hint Hrange. induction requests as [|r rest IH]; [reflexivity|].
  destruct (Hint r (or_introl eq_refl)) as [a Ha].
  assert (Hrest : lr_integer_arrivals rest).
  { intros q Hq. apply Hint; right; exact Hq. }
  specialize (IH Hrest).
  repeat rewrite cycle_demand_cons.
  setoid_rewrite Ha. repeat rewrite cycle_integer_le_test.
  destruct (Z.leb lo a) eqn:E1; destruct (Z.leb a hi) eqn:E2;
    destruct (Z.leb a (cut-1)) eqn:E3; destruct (Z.leb cut a) eqn:E4;
    simpl; try (rewrite IH; ring);
    apply Z.leb_le in E1 || apply Z.leb_gt in E1;
    apply Z.leb_le in E2 || apply Z.leb_gt in E2;
    apply Z.leb_le in E3 || apply Z.leb_gt in E3;
    apply Z.leb_le in E4 || apply Z.leb_gt in E4; exfalso; lia.
Qed.

Lemma cycle_busy_union rho requests lo hi other last :
  lr_integer_arrivals requests ->
  lr_cycle_busy rho requests lo hi -> lr_cycle_busy rho requests other last ->
  (lo <= other <= hi)%Z ->
  lr_cycle_busy rho requests lo (Z.max hi last).
Proof.
  intros Hint [Hrange Hfirst] [Hrange2 Hsecond] Hoverlap.
  split; [lia|]. intros tick Htick.
  destruct (Z_le_gt_dec tick hi) as [Hearly|Hlate].
  - apply Hfirst; lia.
  - destruct (Z.eq_dec lo other) as [E|E].
    + subst other. apply Hsecond; lia.
    + rewrite (cycle_demand_split requests lo other tick Hint ltac:(lia)).
      pose proof (Hfirst (other-1)%Z ltac:(lia)) as Hprefix.
      pose proof (Hsecond tick ltac:(lia)) as Hsuffix.
      assert (Eadd : inject_Z (tick-lo+1) ==
        inject_Z (other-1-lo+1) + inject_Z (tick-other+1)).
      { rewrite <- inject_Z_plus. replace (other-1-lo+1 + (tick-other+1))%Z with (tick-lo+1)%Z by lia. reflexivity. }
      rewrite Eadd. nra.
Qed.

Theorem cycle_maximal_overlap_unique rho requests lo hi other last :
  lr_integer_arrivals requests ->
  lr_cycle_maximal rho requests lo hi -> lr_cycle_maximal rho requests other last ->
  (lo <= other <= hi)%Z -> lo = other /\ hi = last.
Proof.
  intros Hint [Hbusy Hmax] [Hbusy2 Hmax2] Hoverlap.
  pose proof (cycle_busy_union rho requests lo hi other last Hint Hbusy Hbusy2 Hoverlap) as Hu.
  destruct (Hmax lo (Z.max hi last) ltac:(lia) ltac:(lia) Hu) as [_ Ehi].
  destruct (Hmax2 lo (Z.max hi last) ltac:(lia) ltac:(lia) Hu) as [Elo Elast].
  split; [exact Elo|lia].
Qed.
Print Assumptions cycle_maximal_overlap_unique.

Lemma cycle_positive_point_arrival requests time :
  0 < lr_interval_demand requests time time ->
  exists r, In r requests /\ lr_request_arrival r == time.
Proof.
  induction requests as [|r rest IH]; intros Hpositive; [change (0 < 0) in Hpositive; lra|].
  rewrite cycle_demand_cons in Hpositive.
  destruct (Qle_bool time (lr_request_arrival r)) eqn:El;
    destruct (Qle_bool (lr_request_arrival r) time) eqn:Eu; simpl in Hpositive.
  - apply Qle_bool_iff in El, Eu. exists r; split; [left; reflexivity|lra].
  - destruct (IH ltac:(lra)) as [q [Hin E]]. exists q; split; [right; exact Hin|exact E].
  - destruct (IH ltac:(lra)) as [q [Hin E]]. exists q; split; [right; exact Hin|exact E].
  - destruct (IH ltac:(lra)) as [q [Hin E]]. exists q; split; [right; exact Hin|exact E].
Qed.

Theorem maximal_cycle_is_computed rho requests lo hi :
  0 < rho -> rho <= 1 -> lr_history_positive requests ->
  lr_history_arrival_ordered requests -> lr_integer_arrivals requests ->
  (forall r, In r requests -> 1 <= lr_request_size r) ->
  lr_cycle_maximal rho requests lo hi ->
  exists before p after,
    lr_history_partition rho requests = before ++ p :: after /\
    lr_period_base p == inject_Z lo /\
    hi = (Qfloor (lr_busy_end rho (lr_period_block p))-1)%Z /\
    lr_requests_between (inject_Z lo) (inject_Z hi) requests = lr_period_requests p.
Proof.
  intros Hr Hrate Hp Ho Hint Hsizes Hmax.
  destruct Hmax as [[Hrange Hbusy] Hmaximal].
  pose proof (Hbusy lo ltac:(lia)) as Hstart.
  replace (lo-lo+1)%Z with 1%Z in Hstart by lia.
  change (rho * 1 <= lr_interval_demand requests (inject_Z lo) (inject_Z lo)) in Hstart.
  assert (Hdemand : 0 < lr_interval_demand requests (inject_Z lo) (inject_Z lo)) by lra.
  destruct (cycle_positive_point_arrival requests _ Hdemand) as [r [Hin Harrival]].
  assert (Hinpartition : In r (concat (map lr_period_requests (lr_history_partition rho requests)))).
  { rewrite lr_history_partition_exact. exact Hin. }
  apply in_concat in Hinpartition as [rs [Hrs Hlocal]].
  apply in_map_iff in Hrs as [p [Ers Hpin]]. subst rs.
  destruct (in_split p _ Hpin) as [before [after Epart]].
  pose proof (lr_history_partition_virtual rho requests) as Hvirtual.
  apply Forall_forall with (x:=p) in Hvirtual; [|exact Hpin].
  destruct (lr_virtual_period_first_request rho p Hvirtual) as [first [rest [Efirst Hfirst]]].
  assert (Hfirstin : In first requests).
  { rewrite <- (lr_history_partition_exact rho requests). apply in_concat.
    exists (lr_period_requests p). split; [apply in_map; exact Hpin|rewrite Efirst; left; reflexivity]. }
  destruct (Hint first Hfirstin) as [base Hbase].
  assert (Hbasep : lr_period_base p == inject_Z base) by (rewrite Hfirst; exact Hbase).
  assert (Hlocalsizes : forall q, In q (lr_period_requests p) -> 1 <= lr_request_size q).
  { intros q Hq. apply Hsizes. rewrite <- (lr_history_partition_exact rho requests).
    apply in_concat. exists (lr_period_requests p); split; [apply in_map; exact Hpin|exact Hq]. }
  pose proof (lr_history_partition_busy_conditions rho requests Hr Hp Ho p Hpin)
    as [Hbounds _].
  specialize (Hbounds r Hlocal).
  pose proof (unit_period_arrival_margin rho p Hr Hrate Hvirtual Hlocalsizes r Hlocal) as Hmargin.
  assert (Hlower : (base <= lo)%Z).
  { rewrite Zle_Qle. rewrite <- Hbasep, <- Harrival. tauto. }
  assert (Hupper : (lo <= Qfloor (lr_busy_end rho (lr_period_block p))-1)%Z).
  { assert (Hq : inject_Z (lo+1) <= lr_busy_end rho (lr_period_block p)).
    { rewrite inject_Z_plus. rewrite Harrival in Hmargin. exact Hmargin. }
    pose proof (Qfloor_resp_le _ _ Hq) as H. rewrite Qfloor_Z in H. lia. }
  pose proof (computed_unit_period_cycle_maximal rho requests before p after base
    Hr Hrate Hp Ho Hint Hsizes Epart Hbasep) as Hcomputed.
  assert (Hcandidate : lr_cycle_maximal rho requests lo hi).
  { split; [split; assumption|exact Hmaximal]. }
  destruct (cycle_maximal_overlap_unique rho requests base
    (Qfloor (lr_busy_end rho (lr_period_block p))-1)%Z lo hi Hint Hcomputed Hcandidate
    ltac:(lia)) as [Ebase Ehi].
  subst base. exists before,p,after. split; [exact Epart|].
  split; [exact Hbasep|]. split; [symmetry; exact Ehi|].
  rewrite <- Ehi. eapply computed_cycle_exact_owner; eauto.
Qed.
Print Assumptions maximal_cycle_is_computed.
