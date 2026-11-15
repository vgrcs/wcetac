(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Lqa Lists.List.
From WcetProof Require Import LRService LRHistory LRIntervalDemand LRLeftMaximality
  LRPartitionSeparationTests LRIntervalDemandTests.
Import ListNotations.
Local Open Scope Q_scope.

Example middle_period_maximal_both_sides :
  lr_arrival_maximal 1 separation_requests 4 5.
Proof.
  exact (computed_partition_maximal_interval 1 separation_requests
    [separation_first] separation_second [separation_third] ltac:(lra)
    separation_positive separation_arrival_ordered separation_partition_exact).
Qed.

Example starting_inside_earlier_group_fails :
  exists t, (1#2) < t /\ t < 4 /\
    lr_interval_demand separation_requests (1#2) t < 1*(t-(1#2)).
Proof.
  apply (computed_partition_left_maximal 1 separation_requests separation_second);
    [lra|exact separation_positive|exact separation_arrival_ordered| |simpl; lra].
  rewrite separation_partition_exact. simpl; auto.
Qed.

Example starting_in_gap_fails :
  exists t, 3 < t /\ t < 4 /\ lr_interval_demand separation_requests 3 t < 1*(t-3).
Proof.
  apply (computed_partition_left_maximal 1 separation_requests separation_second);
    [lra|exact separation_positive|exact separation_arrival_ordered| |simpl; lra].
  rewrite separation_partition_exact. simpl; auto.
Qed.

Example cannot_merge_first_and_second_periods :
  ~ lr_arrival_busy 1 separation_requests 0 5.
Proof.
  intros Hbusy. destruct middle_period_maximal_both_sides as [_ Hmax].
  destruct (Hmax 0 5 ltac:(lra) ltac:(lra) Hbusy) as [Hstart _]. lra.
Qed.

Example cannot_extend_second_period_to_next_arrival :
  ~ lr_arrival_busy 1 separation_requests 4 7.
Proof.
  intros Hbusy. destruct middle_period_maximal_both_sides as [_ Hmax].
  destruct (Hmax 4 7 ltac:(lra) ltac:(lra) Hbusy) as [_ Hend]. lra.
Qed.

Example rational_equal_left_endpoint :
  lr_requests_from (8#2) separation_requests = lr_requests_from 4 separation_requests.
Proof. apply requests_from_equiv; reflexivity. Qed.
Print Assumptions middle_period_maximal_both_sides.
Print Assumptions cannot_merge_first_and_second_periods.
