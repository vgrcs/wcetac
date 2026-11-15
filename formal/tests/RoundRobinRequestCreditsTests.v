(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Arith Lia QArith.
From WcetProof Require Import RoundRobinResource RoundRobinFIFO RoundRobinObservedFIFO
  RoundRobinRequestCredits.
Import ListNotations.
Local Open Scope nat_scope.
Definition identical_requests tail k :=
  match k with 0 | 1 => (0,2) | S (S rest) => tail rest end.
Example equal_arrivals_sizes_distinct_credits tail :
  (rr_request_credit (identical_requests tail) (fun _ _ => true) 0 1 [0;1]%nat 0%nat 2 == 1)%Q /\
  (rr_request_credit (identical_requests tail) (fun _ _ => true) 0 1 [0;1]%nat 1%nat 2 == 0)%Q.
Proof. split; reflexivity. Qed.
Example later_request_gets_its_own_units tail :
  rr_request_units (identical_requests tail) (fun _ _ => true) 0 1 [0;1] 0 = Some [2;4] /\
  rr_request_units (identical_requests tail) (fun _ _ => true) 0 1 [0;1] 1 = Some [6;8].
Proof. split; reflexivity. Qed.
Example observed_fifo_preserves_boundaries :
  rr_observed_fifo [(0,3);(1,2);(10,1)] (fun _ _ => true) 0 1 [0;1] =
    Some ([[2;4;6];[8;10];[12]],[0;1]).
Proof. reflexivity. Qed.
Example arbitrary_tail_accounting tail others k time :
  (forall j, 0 < snd (tail j)) ->
  (0 <= rr_request_credit (identical_requests tail) others 0 1 [0;1]%nat k time <=
    rr_qnat (snd (identical_requests tail k)))%Q.
Proof.
  intros H. apply rr_request_credit_accounting.
  - repeat constructor; simpl; intuition discriminate.
  - simpl; auto.
  - intros [|[|j]]; simpl; try lia; apply H.
Qed.
Example arbitrary_tail_fifo tail others older younger time :
  (forall j, 0 < snd (tail j)) -> older < younger ->
  (rr_request_credit (identical_requests tail) others 0 1 [0;1]%nat older time <
    rr_qnat (snd (identical_requests tail older)))%Q ->
  (rr_request_credit (identical_requests tail) others 0 1 [0;1]%nat younger time == 0)%Q.
Proof.
  intros H. apply rr_request_credit_fifo.
  - repeat constructor; simpl; intuition discriminate.
  - simpl; auto.
  - intros [|[|j]]; simpl; try lia; apply H.
Qed.
Example arbitrary_tail_full_credit_departure tail others k time :
  (forall j, 0 < snd (tail j)) ->
  (rr_request_credit (identical_requests tail) others 0 1 [0;1]%nat k time ==
    rr_qnat (snd (identical_requests tail k)))%Q ->
  exists finish, rr_fifo_stream_departure (identical_requests tail) others 0 1 [0;1] k finish /\
    (rr_qnat finish <= time)%Q.
Proof.
  intros H. apply rr_request_credit_departure.
  - repeat constructor; simpl; intuition discriminate.
  - simpl; auto.
  - intros [|[|j]]; simpl; try lia; apply H.
Qed.
Print Assumptions arbitrary_tail_accounting.
Print Assumptions arbitrary_tail_fifo.
Print Assumptions arbitrary_tail_full_credit_departure.
