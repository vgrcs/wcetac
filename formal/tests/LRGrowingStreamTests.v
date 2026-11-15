(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Qround Lqa Lia Arith ZArith Lists.List.
From WcetProof Require Import LRArithmetic LRService LRHistory LRUnitService LRGrowingStream.
Import ListNotations.
Local Open Scope Q_scope.

Definition paced_stream k := LRHistoryRequest (inject_Z (Z.of_nat k)) 1 99.
Example infinite_paced_stream_is_locally_finite : lr_stream_locally_finite paced_stream.
Proof.
  intros tick. exists (Z.to_nat (Z.max 0 tick + 1)). intros k Hk.
  change (inject_Z tick < inject_Z (Z.of_nat k)). rewrite <- Zlt_Qlt.
  apply Nat2Z.inj_le in Hk. rewrite Z2Nat.id in Hk by lia.
  pose proof (Z.le_max_r 0 tick). lia.
Qed.
Example infinitely_many_simultaneous_arrivals_excluded :
  ~ lr_stream_locally_finite (fun _ => LRHistoryRequest 0 1 99).
Proof.
  intros H. destruct (H 0%Z) as [n Hn]. specialize (Hn n ltac:(lia)).
  change (0 < 0) in Hn. lra.
Qed.
Example paced_deadline_uses_only_earlier_arrivals :
  lr_finish 2 1 (lr_request_arrival (paced_stream 2))
    (lr_history_envelope 2 1 (lr_stream_prefix paced_stream 2))
    (lr_request_size (paced_stream 2)) == 5.
Proof. vm_compute; reflexivity. Qed.
Example later_arrivals_extend_owning_period :
  lr_history_partition 1 (lr_stream_prefix paced_stream 5) =
    [LRHistoryPeriod 0 (lr_stream_prefix paced_stream 5)].
Proof. vm_compute; reflexivity. Qed.

Lemma paced_sequence_ordered start count :
  lr_history_arrival_ordered (map paced_stream (seq start count)).
Proof.
  revert start. induction count as [|count IH]; intros start.
  - intros before r after E. destruct before; discriminate.
  - simpl. intros before r after E later Hin.
    destruct before as [|head before].
    + simpl in E. inversion E; subst. apply in_map_iff in Hin as [j [<- Hj]].
      apply in_seq in Hj. change (inject_Z (Z.of_nat start) <= inject_Z (Z.of_nat j)).
      rewrite <- Zle_Qle. apply Nat2Z.inj_le; lia.
    + simpl in E. inversion E; subst. eapply IH; eauto.
Qed.
Lemma paced_stream_profile : lr_stream_profile paced_stream.
Proof.
  intros n. unfold lr_stream_prefix. split.
  - apply Forall_forall. intros r Hin. apply in_map_iff in Hin as [j [<- Hj]].
    change (0 < 1); lra.
  - split; [apply paced_sequence_ordered|]. split.
    + intros r Hin. apply in_map_iff in Hin as [j [<- Hj]]. exists (Z.of_nat j); reflexivity.
    + intros r Hin. apply in_map_iff in Hin as [j [<- Hj]]. change (1 <= 1); lra.
Qed.

Example continuing_stream_third_request_completes delivered departure :
  lr_stream_pending_service 2 1 paced_stream delivered ->
  (forall n p, In p (lr_history_partition 1 (lr_stream_prefix paced_stream n)) ->
    unit_accounting lr_request_size delivered (lr_period_requests p) /\
    unit_fifo lr_request_size delivered (lr_period_requests p)) ->
  (forall tick : Z, delivered (paced_stream 2) (inject_Z tick) == 1 ->
    exists f, departure (paced_stream 2) f /\ f <= inject_Z tick) ->
  exists f, departure (paced_stream 2) f /\ f <= 5.
Proof.
  intros Hservice Ha Hd.
  exact (growing_stream_request_completion 2 1 paced_stream delivered departure
    ltac:(lra) ltac:(lra) ltac:(lra) paced_stream_profile infinite_paced_stream_is_locally_finite
    Hservice Ha 2 ltac:(vm_compute; easy) Hd).
Qed.
Print Assumptions infinite_paced_stream_is_locally_finite.
Print Assumptions continuing_stream_third_request_completes.
