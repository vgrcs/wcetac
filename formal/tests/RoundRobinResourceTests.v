(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Arith Bool QArith Lqa.
From WcetProof Require Import RoundRobinResource.
Import ListNotations.
Local Open Scope nat_scope.

Example idle_clients_are_skipped :
  rr_step (fun x => Nat.eqb x 2) [0;1;2] = Some (2,[0;1;2]).
Proof. vm_compute; reflexivity. Qed.
Example winner_rotates_to_tail :
  rr_step (fun _ => true) [0;1;2] = Some (0,[1;2;0]).
Proof. vm_compute; reflexivity. Qed.
Example no_pending_client_no_grant : rr_step (fun _ => false) [0;1;2] = None.
Proof. vm_compute; reflexivity. Qed.
Example two_clients_worst_phase_single_unit :
  rr_serve 3 (fun _ _ => true) 0 1 [0;1] 1 = Some (2,[0;1]).
Proof. vm_compute; reflexivity. Qed.
Example three_clients_three_units :
  rr_serve 11 (fun _ _ => true) 0 2 [0;1;2] 3 = Some (9,[0;1;2]).
Proof. vm_compute; reflexivity. Qed.
Example idle_competitors_accelerate_service :
  rr_serve 11 (fun _ _ => false) 0 2 [0;1;2] 3 = Some (3,[0;1;2]).
Proof. vm_compute; reflexivity. Qed.
Example changing_readiness_does_not_reset_priority :
  rr_serve 5 (fun clock client => Nat.eqb clock client) 0 2 [0;1;2] 1 =
    Some (3,[0;1;2]).
Proof. vm_compute; reflexivity. Qed.
Example two_client_request_lr others clock :
  exists elapsed final,
    rr_serve 3 others clock 1 [0;1] 1 = Some (elapsed,final) /\
    (rr_qnat elapsed <= 3)%Q.
Proof.
  intros. exact (rr_request_completion_lr others clock 1 [0;1] 1
    ltac:(repeat constructor; simpl; intuition discriminate) ltac:(simpl; auto)).
Qed.
Example two_client_parameters :
  (1 / rr_qnat (length [0;1]) == 1#2)%Q /\
  (rr_qnat (length [0;1]-1) == 1)%Q.
Proof. vm_compute; split; reflexivity. Qed.
Print Assumptions two_client_request_lr.
