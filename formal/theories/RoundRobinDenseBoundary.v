(* SPDX-License-Identifier: BSD-3-Clause
   Completion-only credit at slot boundaries is not a dense-time LR curve.
   This is a counterexample to silently reusing the discrete contract, not
   to the RR completion recurrence or the generic conditional LR theorem. *)
From Stdlib Require Import QArith Qminmax Lqa.
From WcetProof Require Import LRService LRCompletion RoundRobinOwnerService.
Local Open Scope Q_scope.

Example rr_two_slot_credit_at_half : rr_completed_unit 2 (3#2) == 0.
Proof. reflexivity. Qed.

Theorem rr_completion_credit_not_dense_pending :
 ~ lr_pending_service 1 (1#2)
   {| lr_busy_base:=0; lr_busy_work:=1 |} (rr_completed_unit 2).
Proof.
 intro H.
 specialize (H (3#2) ltac:(simpl; lra) ltac:(vm_compute; reflexivity)).
 change (Qmax 0 ((1#2)*((3#2)-0-1)) <= 0) in H.
 pose proof (Q.le_max_r 0 ((1#2)*((3#2)-0-1))). lra.
Qed.
Print Assumptions rr_completion_credit_not_dense_pending.
