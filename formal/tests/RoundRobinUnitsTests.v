(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import RoundRobinResource RoundRobinFIFO RoundRobinUnits
  RoundRobinOwnerService.
Import ListNotations.
Local Open Scope nat_scope.
Example three_units_saturated :
  rr_units 3 (fun _ _ => true) 0 1 [0;1] = Some (6,[2;4;6],[0;1]).
Proof. reflexivity. Qed.
Example one_large_request :
  rr_fifo [(0,3)] (fun _ _ => true) 0 1 [0;1] = Some ([6],[0;1]).
Proof. reflexivity. Qed.
Example expanded_request :
  rr_fifo [(0,1);(0,1);(0,1)] (fun _ _ => true) 0 1 [0;1] = Some ([2;4;6],[0;1]).
Proof. reflexivity. Qed.
Example partial_credit_before_request_finishes :
  rr_owner_delivered [2;4;6] 2 = 1 /\ rr_owner_pending [6] 2.
Proof. split; [reflexivity|exists 6; split; [simpl; auto|lia]]. Qed.
Example idle_order_is_retained :
  rr_fifo [(5,3)] (fun _ _ => true) 0 1 [0;1] = Some ([10],[0;1]) /\
  rr_fifo [(5,1);(5,1);(5,1)] (fun _ _ => true) 0 1 [0;1] = Some ([6;8;10],[0;1]).
Proof. split; reflexivity. Qed.
Example arbitrary_readiness_preserves_expansion size others arrival :
  0 < size ->
  exists elapsed finishes final,
    rr_fifo [(arrival,size)] others 0 1 [0;1] = Some ([arrival+elapsed],final) /\
    rr_fifo (repeat (arrival,1) size) others 0 1 [0;1] = Some (finishes,final) /\
    length finishes = size /\ last finishes arrival = arrival+elapsed /\
    Forall (fun finish => arrival < finish /\ finish <= arrival+elapsed) finishes.
Proof.
  intros H. apply (rr_request_unit_expansion size others arrival 0 1 [0;1] H).
  - repeat constructor; simpl; intuition discriminate.
  - simpl; auto.
Qed.
Example extra_fuel_does_not_delay_departure :
  rr_serve 6 (fun _ _ => true) 0 1 [0;1] 3 = Some (6,[0;1]) /\
  rr_serve 100 (fun _ _ => true) 0 1 [0;1] 3 = Some (6,[0;1]).
Proof. split; reflexivity. Qed.
Print Assumptions arbitrary_readiness_preserves_expansion.
