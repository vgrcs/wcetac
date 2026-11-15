(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Resource instance of the identity-preserving generic pending-service
   contract. Service, FIFO and delivery-to-departure are derived, not assumed. *)
From Stdlib Require Import List Arith ZArith Lia QArith Lqa.
From WcetProof Require Import LRHistory LRIndexedStream LRGrowingStream LRCycleBusy
  RoundRobinResource RoundRobinFIFO RoundRobinExpansionDemand RoundRobinUnitAccounting
  RoundRobinRequestCredits RoundRobinFiniteOwnerService RoundRobinMultiOwnerService.
Import ListNotations.
Local Open Scope nat_scope.
Definition rr_stream_projection (stream : nat -> nat*nat) id := rr_request_history (stream id).

Lemma rr_credit_nonnegative stream others clock target order id time :
  (0 <= rr_request_credit stream others clock target order id time)%Q.
Proof.
  unfold rr_request_credit. destruct (rr_request_units stream others clock target order id)
    as [units|]; [pose proof (rr_group_credit_bounds units time); tauto|apply Qle_refl].
Qed.

Theorem rr_generic_busy_period_owned_service stream others target order :
  NoDup order -> In target order ->
  (forall id, 0 < snd (stream id)) ->
  (forall n, lr_history_arrival_ordered (rr_natural_history (map stream (seq 0 n)))) ->
  lr_indexed_stream_pending_service (rr_qnat (length order-1)) (1/rr_qnat (length order))
    (rr_stream_projection stream) (rr_request_credit stream others 0 target order).
Proof.
  intros Hnd Hin Hsizes Hordered n tick Hcut base last Hmax Hbase Hpending.
  assert (Hp : Forall (fun request => 0 < snd request) (map stream (seq 0 n))).
  { apply Forall_forall; intros r Hr. apply in_map_iff in Hr as [id [<- Hid]]. apply Hsizes. }
  change (lr_cycle_maximal (1/rr_qnat (length order))
    (map (fun id => rr_request_history (stream id)) (seq 0 n)) base last) in Hmax.
  assert (Hhistory : map (fun id => rr_request_history (stream id)) (seq 0 n) =
    rr_natural_history (map stream (seq 0 n))).
  { unfold rr_natural_history; rewrite map_map; reflexivity. }
  rewrite Hhistory in Hmax.
  pose proof (rr_original_stream_owner_service stream n others target order base last
    Hnd Hin Hp (Hordered n) Hmax) as Hservice.
  assert (Htheta : (0 <= rr_qnat (length order-1))%Q) by (apply (rr_qnat_le 0); lia).
  assert (HN : (0 < rr_qnat (length order))%Q).
  { unfold rr_qnat. change (inject_Z 0 < inject_Z (Z.of_nat (length order)))%Q.
    rewrite <- Zlt_Qlt. destruct order; simpl in *; [contradiction|lia]. }
  assert (Hr : (0 <= 1/rr_qnat (length order))%Q) by (apply Qle_shift_div_l; lra).
  apply (lr_cycle_to_boundary_owner (fun id => rr_qnat (snd (stream id)))
    (rr_request_credit stream others 0 target order)
    (rr_qnat (length order-1)) (1/rr_qnat (length order)) base
    (filter (fun id => rr_in_interval base last (fst (stream id))) (seq 0 n))
    Htheta Hr ltac:(intros; apply rr_credit_nonnegative) Hservice tick).
  - rewrite Zle_Qle; exact Hbase.
  - exact Hpending.
Qed.

(* All three generic completion premises are facts about the SAME indexed
   continuing execution. Local finiteness remains a workload assumption. *)
Theorem rr_generic_service_accounting_departure stream others target order :
  NoDup order -> In target order ->
  (forall id, 0 < snd (stream id)) ->
  (forall n, lr_history_arrival_ordered (rr_natural_history (map stream (seq 0 n)))) ->
  lr_indexed_stream_pending_service (rr_qnat (length order-1)) (1/rr_qnat (length order))
    (rr_stream_projection stream) (rr_request_credit stream others 0 target order) /\
  (forall id time, (0 <= rr_request_credit stream others 0 target order id time <=
    rr_qnat (snd (stream id)))%Q) /\
  (forall older younger time, older < younger ->
    (rr_request_credit stream others 0 target order older time < rr_qnat (snd (stream older)))%Q ->
    (rr_request_credit stream others 0 target order younger time == 0)%Q) /\
  (forall id time,
    (rr_request_credit stream others 0 target order id time == rr_qnat (snd (stream id)))%Q ->
    exists finish, rr_fifo_stream_departure stream others 0 target order id finish /\
      (rr_qnat finish <= time)%Q).
Proof.
  intros Hnd Hin Hsizes Hordered. split.
  - apply rr_generic_busy_period_owned_service; assumption.
  - split; [apply rr_request_credit_accounting; assumption|].
    split; [intros; eapply rr_request_credit_fifo; eauto|].
    intros; eapply rr_request_credit_departure; eauto.
Qed.
Print Assumptions rr_generic_busy_period_owned_service.
Print Assumptions rr_generic_service_accounting_departure.

(* The same executable resource also supplies actual departures bounded by
   the LR recurrence. This reuses the existing FIFO recurrence proof rather
   than asserting a completion event as part of a service assumption. *)
Theorem rr_service_and_completion_recurrence stream others target order :
  NoDup order -> In target order ->
  (forall id, 0 < snd (stream id)) ->
  (forall n, lr_history_arrival_ordered (rr_natural_history (map stream (seq 0 n)))) ->
  lr_indexed_stream_pending_service (rr_qnat (length order-1)) (1/rr_qnat (length order))
    (rr_stream_projection stream) (rr_request_credit stream others 0 target order) /\
  forall k, exists finish bound,
    nth_error (rr_envelopes (length order) (rr_qnat 0) (map stream (seq 0 (S k)))) k = Some bound /\
    rr_fifo_stream_departure stream others 0 target order k finish /\ (rr_qnat finish <= bound)%Q.
Proof.
  intros Hnd Hin Hsizes Hordered. split.
  - apply rr_generic_busy_period_owned_service; assumption.
  - apply rr_fifo_every_stream_request_completes; [exact Hnd|exact Hin|apply Qle_refl].
Qed.
Print Assumptions rr_service_and_completion_recurrence.
