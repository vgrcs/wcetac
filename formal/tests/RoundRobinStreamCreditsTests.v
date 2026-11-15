(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Arith Lia QArith.
From WcetProof Require Import LRHistory LRDiscreteService RoundRobinResource
  RoundRobinFIFO RoundRobinOwnerArrival RoundRobinComposition
  RoundRobinPartitionExecution RoundRobinStreamCredits.
Import ListNotations.
Local Open Scope nat_scope.
Definition stream_example (tail : nat -> nat*nat) k :=
  match k with 0 => (0,1) | 1 => (2,1) | 2 => (7,1) | 3 => (8,1)
  | S (S (S (S rest))) => tail rest end.
Definition indexed_owners := [RROwnerBlock 0 [0;1] [0;2]; RROwnerBlock 7 [2;3] [7;8]].
Definition indexed_history := map rr_unit_history_request [0;2;7;8].

Example stream_owners_arbitrary_future tail others block :
  In block indexed_owners ->
  lr_cycle_owner_service (fun _ : nat => 1%Q)
    (rr_stream_credit (stream_example tail) others 0 1 [0;1])
    (rr_qnat 1) (1/rr_qnat 2)%Q (Z.of_nat (rr_block_base block)) (rr_block_ids block).
Proof.
  apply (rr_computed_stream_owner_contract (stream_example tail) 4
    indexed_history indexed_owners others 1 [0;1]).
  - repeat constructor; simpl; intuition discriminate.
  - simpl; auto.
  - repeat constructor; vm_compute; easy.
  - vm_compute; reflexivity.
  - repeat constructor.
  - reflexivity.
  - reflexivity.
Qed.
Example future_does_not_change_departure tail :
  rr_stream_finish (stream_example tail) (fun _ _ => true) 0 1 [0;1] 3 = Some 10.
Proof. reflexivity. Qed.
Example owner_credit_before_completion tail :
  (rr_stream_credit (stream_example tail) (fun _ _ => true) 0 1 [0;1]%nat 2%nat 7 == 0)%Q.
Proof. reflexivity. Qed.
Example owner_credit_at_completion tail :
  (rr_stream_credit (stream_example tail) (fun _ _ => true) 0 1 [0;1]%nat 2%nat 8 == 1)%Q.
Proof. reflexivity. Qed.
Example request_without_admitted_client_is_not_completed :
  rr_stream_finish (fun _ => (0,1)) (fun _ _ => false) 0 1 [] 0 = None.
Proof. reflexivity. Qed.
Print Assumptions stream_owners_arbitrary_future.

From WcetProof Require Import LRCycleBusy LRIntervalDemand LRIntervalDemandTests.
Example stream_service_for_any_maximal_interval tail others lo hi :
  lr_cycle_maximal (1/rr_qnat 2) indexed_history lo hi ->
  exists block, In block indexed_owners /\ Z.of_nat (rr_block_base block) = lo /\
    lr_requests_between (inject_Z lo) (inject_Z hi) indexed_history =
      map rr_unit_history_request (rr_block_arrivals block) /\
    lr_cycle_owner_service (fun _ : nat => 1%Q)
      (rr_stream_credit (stream_example tail) others 0 1 [0;1])
      (rr_qnat 1) (1/rr_qnat 2) lo (rr_block_ids block).
Proof.
  apply (rr_arbitrary_maximal_stream_owner (stream_example tail) 4
    indexed_history indexed_owners others 1 [0;1] lo hi).
  - repeat constructor; simpl; intuition discriminate.
  - simpl; auto.
  - repeat constructor; vm_compute; easy.
  - unfold indexed_history; cbn [map].
    repeat (apply interval_order_cons; [intros r H; simpl in H;
      repeat destruct H as [<-|H]; try contradiction; vm_compute; easy|]).
    exact interval_order_nil.
  - intros r H; unfold indexed_history in H; simpl in H.
    destruct H as [<-|[<-|[<-|[<-|[]]]]];
      [exists 0%Z|exists 2%Z|exists 7%Z|exists 8%Z]; reflexivity.
  - intros r H; unfold indexed_history in H; simpl in H.
    destruct H as [<-|[<-|[<-|[<-|[]]]]]; vm_compute; easy.
  - vm_compute; reflexivity.
  - repeat constructor.
  - reflexivity.
  - reflexivity.
Qed.
Print Assumptions stream_service_for_any_maximal_interval.
