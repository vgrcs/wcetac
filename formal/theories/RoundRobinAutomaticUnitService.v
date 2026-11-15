(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Derive block representation and service for arbitrary maximal unit owners.
   No block annotation, coverage schedule or service premise is supplied. *)
From Stdlib Require Import List Arith ZArith Lia QArith.
From WcetProof Require Import LRHistory LRIntervalDemand LRCycleBusy LRDiscreteService
  RoundRobinResource RoundRobinOwnerArrival RoundRobinComposition
  RoundRobinPartitionEncoding RoundRobinPartitionExecution RoundRobinStreamCredits.
Import ListNotations.
Local Open Scope nat_scope.

Theorem rr_automatic_unit_owner_service arrivals n others target order lo hi :
  NoDup order -> In target order ->
  lr_history_arrival_ordered (map rr_unit_history_request (map arrivals (seq 0 n))) ->
  lr_cycle_maximal (1/rr_qnat (length order))
    (map rr_unit_history_request (map arrivals (seq 0 n))) lo hi ->
  exists blocks block,
    lr_history_partition (1/rr_qnat (length order))
      (map rr_unit_history_request (map arrivals (seq 0 n))) = map rr_block_history blocks /\
    concat (map rr_block_ids blocks) = seq 0 n /\ In block blocks /\
    Z.of_nat (rr_block_base block) = lo /\
    lr_requests_between (inject_Z lo) (inject_Z hi)
      (map rr_unit_history_request (map arrivals (seq 0 n))) =
      map rr_unit_history_request (rr_block_arrivals block) /\
    lr_cycle_owner_service (fun _ : nat => 1%Q)
      (rr_stream_credit (fun k => (arrivals k,1)) others 0 target order)
      (rr_qnat (length order-1)) (1/rr_qnat (length order)) lo (rr_block_ids block).
Proof.
  intros Hnd Hin Ho Hmax.
  set (source := map arrivals (seq 0 n)).
  destruct (rr_computed_unit_partition_encoding (1/rr_qnat (length order)) source)
    as [blocks [E [Hlength Hids]]].
  assert (Hsource_length : length source = n) by (unfold source; rewrite length_map,length_seq; reflexivity).
  rewrite Hsource_length in Hids.
  assert (Hrequests : rr_blocks_requests blocks = map (fun k => (arrivals k,1)) (seq 0 n)).
  { rewrite (rr_unit_encoded_requests (length order) source blocks E).
    unfold source. rewrite map_map. reflexivity. }
  assert (Hp : lr_history_positive (map rr_unit_history_request source)).
  { apply Forall_forall; intros r Hr. apply in_map_iff in Hr as [a [<- Ha]]. vm_compute; easy. }
  assert (Hi : lr_integer_arrivals (map rr_unit_history_request source)).
  { intros r Hr. apply in_map_iff in Hr as [a [<- Ha]]. exists (Z.of_nat a); reflexivity. }
  assert (Hs : forall r, In r (map rr_unit_history_request source) -> (1 <= lr_request_size r)%Q).
  { intros r Hr. apply in_map_iff in Hr as [a [<- Ha]]. apply Qle_refl. }
  destruct (rr_arbitrary_maximal_stream_owner (fun k => (arrivals k,1)) n
    (map rr_unit_history_request source) blocks others target order lo hi
    Hnd Hin Hp Ho Hi Hs E Hlength Hids Hrequests Hmax)
    as [block [Hblock [Hbase [Howner Hservice]]]].
  exists blocks,block. repeat split; assumption.
Qed.
Print Assumptions rr_automatic_unit_owner_service.
