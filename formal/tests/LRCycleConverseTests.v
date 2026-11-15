(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List ZArith Lia QArith Qround Lqa.
From WcetProof Require Import LRHistory LRService LRIntervalDemand LRCycleBusy
  LRCycleConverse LRPartitionSeparationTests LRIntervalDemandTests LRCycleBusyTests.
Import ListNotations.
Local Open Scope Q_scope.
Example every_maximal_separated_interval lo hi :
  lr_cycle_maximal 1 separation_requests lo hi ->
  (lo = 0%Z /\ hi = 1%Z) \/ (lo = 4%Z /\ hi = 4%Z) \/ (lo = 7%Z /\ hi = 7%Z).
Proof.
  intros H.
  destruct (maximal_cycle_is_computed 1 separation_requests lo hi ltac:(lra) ltac:(lra)
    separation_positive separation_arrival_ordered separation_integer_arrivals
    ltac:(intros r [<-|[<-|[<-|[<-|[]]]]]; vm_compute; easy) H)
    as [before [p [after [E [Hbase [Hend Howner]]]]]].
  assert (Hin : In p (lr_history_partition 1 separation_requests)).
  { rewrite E; apply in_or_app; right; left; reflexivity. }
  rewrite separation_partition_exact in Hin.
  destruct Hin as [<-|[<-|[<-|[]]]];
    vm_compute in Hend; subst hi;
    cbn [separation_first separation_second separation_third lr_period_base] in Hbase;
    unfold Qeq in Hbase; simpl in Hbase;
    lia.
Qed.
Example fractional_maximal_is_computed lo hi :
  lr_cycle_maximal (2#3) fractional_requests lo hi ->
  exists before p after,
    lr_history_partition (2#3) fractional_requests = before ++ p::after /\
    lr_period_base p == inject_Z lo /\
    hi = (Qfloor (lr_busy_end (2#3) (lr_period_block p))-1)%Z /\
    lr_requests_between (inject_Z lo) (inject_Z hi) fractional_requests = lr_period_requests p.
Proof.
  apply maximal_cycle_is_computed; try lra.
  - repeat constructor; vm_compute; easy.
  - apply interval_order_cons; [intros r []|exact interval_order_nil].
  - intros r [<-|[]]; exists 1%Z; reflexivity.
  - intros r [<-|[]]; vm_compute; easy.
Qed.
Print Assumptions every_maximal_separated_interval.
Print Assumptions fractional_maximal_is_computed.
