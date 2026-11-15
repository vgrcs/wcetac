(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Lqa Lists.List.
From WcetProof Require Import LRService LRHistory LRPendingEvents LRPendingOwnership LRBusyMaximality.
Import ListNotations.
Local Open Scope Q_scope.

Definition busy_first := LRPendingRequest 0 0 0 1.
Definition busy_tie := LRPendingRequest 1 0 1 1.
Definition busy_late := LRPendingRequest 2 0 2 1.
Definition busy_half := LRPendingRequest 3 0 (1#2) 1.

Example exact_endpoint_keeps_one_owner :
  lr_pending_partition 1 [busy_first; busy_tie] =
    [LRPendingPeriod busy_first [busy_tie]].
Proof. vm_compute; reflexivity. Qed.
Example strict_gap_starts_second_owner :
  lr_pending_partition 1 [busy_first; busy_late] =
    [LRPendingPeriod busy_first []; LRPendingPeriod busy_late []].
Proof. vm_compute; reflexivity. Qed.
Example fractional_endpoint_keeps_one_owner :
  lr_pending_partition 2 [busy_first; busy_half] =
    [LRPendingPeriod busy_first [busy_half]].
Proof. vm_compute; reflexivity. Qed.

Definition busy_history_first := LRHistoryRequest 0 1 99.
Definition busy_history_late := LRHistoryRequest 2 1 100.

Example strict_gap_right_maximal :
  lr_right_maximal 1 0 1
    (lr_history_arrived [busy_history_first; busy_history_late]).
Proof.
  change (lr_right_maximal 1
    (lr_period_base (lr_period_start busy_history_first))
    (lr_busy_end 1 (lr_period_block (lr_period_start busy_history_first)))
    (lr_history_arrived (lr_period_requests (lr_period_start busy_history_first) ++
      busy_history_late :: []))).
  apply busy_restart_right_maximal.
  - lra.
  - apply LRBusyStart.
  - constructor; [vm_compute; easy|constructor].
  - constructor; [vm_compute; easy|constructor].
  - intros before r after E later Hin.
    destruct before as [|first rest].
    + simpl in E. inversion E; subst. contradiction.
    + simpl in E. inversion E. destruct rest; discriminate.
  - vm_compute; reflexivity.
Qed.

Example tied_history_has_no_finite_finish_premise :
  lr_virtual_busy_period 1
    (lr_pending_period_image (fun _ => 0) (LRPendingPeriod busy_first [busy_tie])).
Proof.
  apply (pending_period_virtual_image 1 [busy_first; busy_tie]).
  rewrite exact_endpoint_keeps_one_owner. simpl; auto.
Qed.
Print Assumptions strict_gap_right_maximal.
Print Assumptions tied_history_has_no_finite_finish_premise.
