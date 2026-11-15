(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Lqa Lists.List.
From WcetProof Require Import LRService LRHistory LRPendingEvents LRPendingOwnership
  LRBusyMaximality LRPartitionSeparation LRBusyMaximalityTests.
Import ListNotations.
Local Open Scope Q_scope.

Definition separation_requests :=
  [LRHistoryRequest 0 1 99; LRHistoryRequest 1 1 99;
   LRHistoryRequest 4 1 99; LRHistoryRequest 7 1 99].
Definition separation_first := LRHistoryPeriod 0
  [LRHistoryRequest 0 1 99; LRHistoryRequest 1 1 99].
Definition separation_second := lr_period_start (LRHistoryRequest 4 1 99).
Definition separation_third := lr_period_start (LRHistoryRequest 7 1 99).
Example separation_partition_exact :
  lr_history_partition 1 separation_requests =
    [separation_first; separation_second; separation_third].
Proof. vm_compute; reflexivity. Qed.
Lemma separation_positive : lr_history_positive separation_requests.
Proof. repeat constructor; vm_compute; easy. Qed.
Example separation_three_periods :
  period_chain 1 [separation_first; separation_second; separation_third].
Proof.
  rewrite <- separation_partition_exact. apply computed_partition_separated;
    [lra|exact separation_positive].
Qed.
Example separation_nonadjacent_gap : period_before 1 separation_first separation_third.
Proof.
  apply (computed_partition_later_gap 1 separation_requests [] separation_first
    [separation_second; separation_third] separation_third);
    [lra|exact separation_positive|exact separation_partition_exact|simpl; auto].
Qed.
Example separation_no_overlapping_ranges :
  ~ exists t, 0 <= t /\ t <= 2 /\ 4 <= t /\ t <= 5.
Proof.
  exact (computed_period_ranges_disjoint 1 separation_requests [] separation_first []
    separation_second [separation_third] ltac:(lra) separation_positive separation_partition_exact).
Qed.
Example pending_tied_partition_separated :
  period_chain 1 (map (lr_pending_period_image (fun _ => 0))
    (lr_pending_partition 1 [busy_first; busy_tie; busy_late])).
Proof.
  apply pending_partition_separated; [lra|]. repeat constructor; vm_compute; easy.
Qed.
Print Assumptions separation_three_periods.
Print Assumptions separation_no_overlapping_ranges.
