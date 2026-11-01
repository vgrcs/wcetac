(* BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Qminmax Lists.List.
From WcetProof Require Import LRArithmetic LRService LRHistory.
Import ListNotations.
Local Open Scope Q_scope.

Definition history_r0 := LRHistoryRequest 0 1 1.
Definition history_r1 := LRHistoryRequest 1 1 5.
Definition history_r10 := LRHistoryRequest 10 1 13.

(* This is a partition/envelope test, not an assertion that these actual
   finishes satisfy the stronger per-period packet service guarantee. *)
Example history_partition_keeps_prefix :
  List.length (lr_history_partition (1#2) [history_r0; history_r1; history_r10]) = 2%nat.
Proof. vm_compute; reflexivity. Qed.

Example history_second_completion_envelope :
  lr_history_envelope 1 (1#2) [history_r0; history_r1] == 5.
Proof. vm_compute; reflexivity. Qed.

Example history_new_period_completion_envelope :
  lr_history_envelope 1 (1#2) [history_r0; history_r1; history_r10] == 13.
Proof. vm_compute; reflexivity. Qed.

Example history_touching_arrival_continues_period :
  List.length (lr_history_partition (1#2) [history_r0; LRHistoryRequest 2 1 4]) = 1%nat.
Proof. vm_compute; reflexivity. Qed.

Example history_strict_gap_starts_period :
  List.length (lr_history_partition (1#2) [history_r0; LRHistoryRequest (5#2) 1 5]) = 2%nat.
Proof. vm_compute; reflexivity. Qed.

Definition history_unit_request := LRHistoryRequest 0 1 1.
Definition history_unit_fluid_progress (_ : lr_history_request) time := Qmin 1 (Qmax 0 time).

Example history_packet_service_before_completion :
  lr_history_served [history_unit_request] (1#2) == 0.
Proof. vm_compute; reflexivity. Qed.

Example history_fluid_service_before_completion :
  lr_progress_served history_unit_fluid_progress [history_unit_request] (1#2) == (1#2).
Proof. vm_compute; reflexivity. Qed.

Print Assumptions lr_history_request_ownership.
Print Assumptions lr_history_partition_exact.
Print Assumptions lr_history_server_finish_recurrence.
Print Assumptions lr_history_partition_busy_conditions.
Print Assumptions lr_history_adjacent_period_gap.
Print Assumptions lr_period_demand_fails_after_end.
Print Assumptions lr_progress_history_server_finish_recurrence.
Print Assumptions lr_packet_progress_valid.
