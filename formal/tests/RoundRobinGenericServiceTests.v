(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Arith ZArith Lia QArith Lqa.
From WcetProof Require Import LRHistory LRGrowingStream LRIndexedStream
  RoundRobinResource RoundRobinExpansionDemand RoundRobinRequestCredits
  RoundRobinMultiOwnerService RoundRobinGenericService.
Import ListNotations.
Local Open Scope nat_scope.
Definition rising_requests (id : nat) := (id,2).
Lemma rising_profile n :
  lr_history_arrival_ordered (rr_natural_history (map rising_requests (seq 0 n))).
Proof.
  assert (H : forall count start, lr_history_arrival_ordered
    (rr_natural_history (map rising_requests (seq start count)))).
  { intros count. induction count; intros start.
    - intros before r after E; destruct before; discriminate.
    - change (lr_history_arrival_ordered (rr_request_history (rising_requests start)::
        rr_natural_history (map rising_requests (seq (S start) count)))).
      apply rr_history_order_cons; [|apply IHcount].
      intros r Hin. apply in_map_iff in Hin as [q [<- Hq]].
      apply in_map_iff in Hq as [id [<- Hid]]. apply in_seq in Hid.
      change (rr_qnat start <= rr_qnat id)%Q. apply rr_qnat_le; lia. }
  apply H.
Qed.
Example actual_generic_contract others :
  lr_indexed_stream_pending_service (rr_qnat 1) (1/rr_qnat 2)%Q
    (rr_stream_projection rising_requests) (rr_request_credit rising_requests others 0 1 [0;1]).
Proof.
  apply (rr_generic_busy_period_owned_service rising_requests others 1 [0;1]).
  - repeat constructor; simpl; intuition discriminate.
  - simpl; auto.
  - intros id; simpl; lia.
  - apply rising_profile.
Qed.
Example actual_arrival_cut : lr_stream_cut (rr_stream_projection rising_requests) 3 2%Z.
Proof.
  intros id Hid. change (inject_Z 2 < inject_Z (Z.of_nat id))%Q.
  rewrite <- Zlt_Qlt; lia.
Qed.

(* This demonstrates why projecting away identity cannot unconditionally
   instantiate the old record-keyed delivered function. *)
Definition identical_stream (_ : nat) := (0,2).
Example identical_projection_cannot_encode_distinct_credits :
  ~ exists delivered : lr_history_request -> Q -> Q,
    forall id time, (rr_request_credit identical_stream (fun _ _ => true) 0 1 [0;1]%nat id time ==
      delivered (rr_stream_projection identical_stream id) time)%Q.
Proof.
  intros [delivered H]. pose proof (H 0 2%Q) as H0. pose proof (H 1 2%Q) as H1.
  change (1 == delivered (rr_request_history (0,2)%nat) 2)%Q in H0.
  change (0 == delivered (rr_request_history (0,2)%nat) 2)%Q in H1. lra.
Qed.
Example legacy_contract_is_preserved_when_credits_agree theta rho stream delivered indexed :
  (forall id time, (indexed id time == delivered (stream id) time)%Q) ->
  (lr_indexed_stream_pending_service theta rho stream indexed <->
   lr_stream_pending_service theta rho stream delivered).
Proof. apply lr_indexed_legacy_service_equivalence. Qed.
Print Assumptions actual_generic_contract.
Print Assumptions identical_projection_cannot_encode_distinct_credits.
Print Assumptions legacy_contract_is_preserved_when_credits_agree.
