(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Qround Lqa Lists.List.
From WcetProof Require Import LRArithmetic LRService LRHistory LRUnitService
  LRIntervalDemand LRCycleBusy LRCycleOwnership LRCycleMaximalService
  LRPartitionSeparationTests LRIntervalDemandTests LRCycleBusyTests.
Import ListNotations.
Local Open Scope Q_scope.

Example tied_arrival_discrete_owner :
  lr_requests_between 0 1 separation_requests = lr_period_requests separation_first.
Proof.
  exact (computed_cycle_exact_owner 1 separation_requests [] separation_first
    [separation_second; separation_third] 0 ltac:(lra) ltac:(lra)
    separation_positive separation_arrival_ordered separation_integer_arrivals
    ltac:(intros r [<-|[<-|[<-|[<-|[]]]]]; vm_compute; easy)
    separation_partition_exact ltac:(reflexivity)).
Qed.
Example middle_cycle_excludes_other_owners :
  lr_requests_between 4 4 separation_requests = [LRHistoryRequest 4 1 99].
Proof.
  exact (computed_cycle_exact_owner 1 separation_requests [separation_first]
    separation_second [separation_third] 4 ltac:(lra) ltac:(lra)
    separation_positive separation_arrival_ordered separation_integer_arrivals
    ltac:(intros r [<-|[<-|[<-|[<-|[]]]]]; vm_compute; easy)
    separation_partition_exact ltac:(reflexivity)).
Qed.
Example fractional_end_preserves_owner :
  lr_requests_between 1 1 fractional_requests = lr_period_requests fractional_period.
Proof.
  apply (computed_cycle_exact_owner (2#3) fractional_requests [] fractional_period [] 1);
    try (vm_compute; easy).
  - repeat constructor; vm_compute; easy.
  - apply interval_order_cons; [intros r []|exact interval_order_nil].
  - intros r [<-|[]]; exists 1%Z; reflexivity.
  - intros r [<-|[]]; vm_compute; easy.
Qed.

(* The stored historical finish 99 is not an operational departure premise.
   The selected request is the second request of a nonempty owning period. *)
Example second_request_completion_from_cycle_contract delivered departure :
  lr_cycle_maximal_service 2 1 separation_requests delivered ->
  (forall p, In p (lr_history_partition 1 separation_requests) ->
    unit_accounting lr_request_size delivered (lr_period_requests p) /\
    unit_fifo lr_request_size delivered (lr_period_requests p)) ->
  (forall tick : Z, delivered (LRHistoryRequest 1 1 99) (inject_Z tick) == 1 ->
    exists f, departure (LRHistoryRequest 1 1 99) f /\ f <= inject_Z tick) ->
  exists f, departure (LRHistoryRequest 1 1 99) f /\ f <= 4.
Proof.
  intros Hservice Haccount Hdeparture.
  exact (cycle_maximal_service_request_recurrence 2 1 separation_requests delivered departure
    ltac:(lra) ltac:(lra) ltac:(lra) separation_positive separation_arrival_ordered
    separation_integer_arrivals
    ltac:(intros r [<-|[<-|[<-|[<-|[]]]]]; vm_compute; easy)
    Hservice Haccount [LRHistoryRequest 0 1 99] (LRHistoryRequest 1 1 99)
    [LRHistoryRequest 4 1 99; LRHistoryRequest 7 1 99] eq_refl
    ltac:(vm_compute; easy) Hdeparture).
Qed.
Print Assumptions tied_arrival_discrete_owner.
Print Assumptions second_request_completion_from_cycle_contract.
Example fractional_cycle_completion_rounds_once delivered departure :
  lr_cycle_maximal_service 0 (2#3) fractional_requests delivered ->
  (forall p, In p (lr_history_partition (2#3) fractional_requests) ->
    unit_accounting lr_request_size delivered (lr_period_requests p) /\
    unit_fifo lr_request_size delivered (lr_period_requests p)) ->
  (forall tick : Z, delivered (LRHistoryRequest 1 1 99) (inject_Z tick) == 1 ->
    exists f, departure (LRHistoryRequest 1 1 99) f /\ f <= inject_Z tick) ->
  exists f, departure (LRHistoryRequest 1 1 99) f /\ f <= 3.
Proof.
  intros Hservice Haccount Hdeparture.
  apply (cycle_maximal_service_request_recurrence 0 (2#3) fractional_requests
    delivered departure ltac:(lra) ltac:(lra) ltac:(lra)
    ltac:(repeat constructor; vm_compute; easy)
    ltac:(apply interval_order_cons; [intros r []|exact interval_order_nil])
    ltac:(intros r [<-|[]]; exists 1%Z; reflexivity)
    ltac:(intros r [<-|[]]; vm_compute; easy)
    Hservice Haccount [] (LRHistoryRequest 1 1 99) [] eq_refl
    ltac:(vm_compute; easy) Hdeparture).
Qed.
Example discrete_filter_preserves_duplicate_entries :
  lr_requests_between 1 1 [LRHistoryRequest 1 1 99; LRHistoryRequest 1 1 99] =
    [LRHistoryRequest 1 1 99; LRHistoryRequest 1 1 99].
Proof. vm_compute; reflexivity. Qed.
Print Assumptions fractional_cycle_completion_rounds_once.
