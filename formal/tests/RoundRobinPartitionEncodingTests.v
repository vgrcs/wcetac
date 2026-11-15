(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Arith ZArith Lia QArith Lqa.
From WcetProof Require Import LRHistory LRCycleBusy LRIntervalDemandTests
  RoundRobinResource RoundRobinOwnerArrival RoundRobinComposition
  RoundRobinPartitionExecution RoundRobinPartitionEncoding RoundRobinAutomaticUnitService
  RoundRobinStreamCredits LRDiscreteService LRIntervalDemand.
Import ListNotations.
Local Open Scope nat_scope.
Example empty_partition_encoding :
  lr_history_partition (1/rr_qnat 2)%Q [] = map rr_block_history [] /\
  concat (map rr_block_ids []) = seq 0 0.
Proof. split; reflexivity. Qed.
Example repeated_arrivals_get_dense_occurrences :
  exists blocks,
    lr_history_partition (1/rr_qnat 2)%Q (map rr_unit_history_request [0;0;7;7]) = map rr_block_history blocks /\
    Forall (fun b => length (rr_block_ids b) = length (rr_block_arrivals b)) blocks /\
    concat (map rr_block_ids blocks) = [0;1;2;3].
Proof. apply rr_computed_unit_partition_encoding. Qed.
Definition tied_history := map rr_unit_history_request [0;0].
Lemma tied_ordered : lr_history_arrival_ordered tied_history.
Proof.
  unfold tied_history; cbn [map].
  apply interval_order_cons; [intros r [<-|[]]; apply Qle_refl|].
  apply interval_order_cons; [intros r []|apply interval_order_nil].
Qed.
Lemma tied_maximal : lr_cycle_maximal (1/rr_qnat 2)%Q tied_history 0%Z 3%Z.
Proof.
  apply (computed_unit_period_cycle_maximal (1/rr_qnat 2)%Q tied_history []
    (LRHistoryPeriod 0%Q tied_history) [] 0%Z).
  - vm_compute; easy.
  - vm_compute; easy.
  - repeat constructor; vm_compute; easy.
  - exact tied_ordered.
  - intros r [<-|[<-|[]]]; exists 0%Z; reflexivity.
  - intros r [<-|[<-|[]]]; apply Qle_refl.
  - reflexivity.
  - reflexivity.
Qed.
Example repeated_arrival_service_without_supplied_blocks others :
  exists blocks block,
    lr_history_partition (1/rr_qnat 2)%Q tied_history = map rr_block_history blocks /\
    concat (map rr_block_ids blocks) = [0;1] /\ In block blocks /\
    Z.of_nat (rr_block_base block) = 0%Z /\
    lr_requests_between 0%Q 3%Q tied_history = map rr_unit_history_request (rr_block_arrivals block) /\
    lr_cycle_owner_service (fun _ : nat => 1%Q)
      (rr_stream_credit (fun _ => (0,1)) others 0 1 [0;1])
      (rr_qnat 1) (1/rr_qnat 2)%Q 0%Z (rr_block_ids block).
Proof.
  apply (rr_automatic_unit_owner_service (fun _ => 0) 2 others 1 [0;1] 0%Z 3%Z).
  - repeat constructor; simpl; intuition discriminate.
  - simpl; auto.
  - exact tied_ordered.
  - exact tied_maximal.
Qed.
Print Assumptions repeated_arrivals_get_dense_occurrences.
Print Assumptions repeated_arrival_service_without_supplied_blocks.
