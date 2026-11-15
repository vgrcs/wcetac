(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Qround Lqa Lia Lists.List.
From WcetProof Require Import LRService LRHistory LRIntervalDemand LRCycleBusy
  LRPartitionSeparationTests LRIntervalDemandTests.
Import ListNotations.
Local Open Scope Q_scope.

Lemma separation_integer_arrivals : lr_integer_arrivals separation_requests.
Proof.
  intros r [<-|[<-|[<-|[<-|[]]]]];
    [exists 0%Z|exists 1%Z|exists 4%Z|exists 7%Z]; reflexivity.
Qed.
Example integer_endpoint_last_cycle :
  lr_cycle_maximal 1 separation_requests 4 4.
Proof.
  exact (computed_unit_period_cycle_maximal 1 separation_requests
    [separation_first] separation_second [separation_third] 4
    ltac:(lra) ltac:(lra) separation_positive separation_arrival_ordered
    separation_integer_arrivals
    ltac:(intros r [<-|[<-|[<-|[<-|[]]]]]; vm_compute; easy)
    separation_partition_exact ltac:(reflexivity)).
Qed.
Example endpoint_tie_keeps_same_period :
  lr_cycle_maximal 1 separation_requests 0 1.
Proof.
  exact (computed_unit_period_cycle_maximal 1 separation_requests
    [] separation_first [separation_second; separation_third] 0
    ltac:(lra) ltac:(lra) separation_positive separation_arrival_ordered
    separation_integer_arrivals
    ltac:(intros r [<-|[<-|[<-|[<-|[]]]]]; vm_compute; easy)
    separation_partition_exact ltac:(reflexivity)).
Qed.
Example cannot_count_arrival_at_next_cycle_early :
  ~ lr_cycle_busy 1 separation_requests 4 7.
Proof.
  intros [_ H]. specialize (H 5%Z ltac:(lia)). vm_compute in H. exact (H eq_refl).
Qed.
Definition fractional_requests := [LRHistoryRequest 1 1 99].
Definition fractional_period := lr_period_start (LRHistoryRequest 1 1 99).
Example fractional_virtual_end :
  lr_busy_end (2#3) (lr_period_block fractional_period) == 5#2.
Proof. vm_compute; reflexivity. Qed.
Example fractional_period_last_cycle :
  lr_cycle_maximal (2#3) fractional_requests 1 1.
Proof.
  apply (computed_unit_period_cycle_maximal (2#3) fractional_requests
    [] fractional_period [] 1); try (vm_compute; easy).
  - repeat constructor; vm_compute; easy.
  - apply interval_order_cons; [intros r []|exact interval_order_nil].
  - intros r [<-|[]]; exists 1%Z; reflexivity.
  - intros r [<-|[]]; vm_compute; easy.
Qed.
Example fractional_tail_is_not_a_full_busy_cycle :
  ~ lr_cycle_busy (2#3) fractional_requests 1 2.
Proof.
  intros [_ H]. specialize (H 2%Z ltac:(lia)). vm_compute in H. exact (H eq_refl).
Qed.
Print Assumptions integer_endpoint_last_cycle.
Print Assumptions fractional_period_last_cycle.
