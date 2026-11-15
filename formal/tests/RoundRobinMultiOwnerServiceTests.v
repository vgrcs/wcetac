(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Arith ZArith Lia QArith.
From WcetProof Require Import LRHistory LRCycleBusy LRDiscreteService
  RoundRobinResource RoundRobinExpansionDemand RoundRobinRequestCredits
  RoundRobinFiniteOwnerService RoundRobinMultiOwnerService.
Import ListNotations.
Local Open Scope nat_scope.
Definition two_large_requests (tail : nat -> nat*nat) k :=
  match k with 0 | 1 => (0,2) | S (S j) => tail j end.
Definition two_large_history := rr_natural_history [(0,2);(0,2)].
Lemma two_large_ordered : lr_history_arrival_ordered two_large_history.
Proof.
  unfold two_large_history,rr_natural_history; cbn [map].
  apply rr_history_order_cons; [intros r [<-|[]]; apply Qle_refl|].
  apply rr_history_order_cons; [intros r []|].
  intros before r after E; destruct before; discriminate.
Qed.
Lemma two_large_maximal : lr_cycle_maximal (1/rr_qnat 2)%Q two_large_history 0%Z 7%Z.
Proof.
  apply (computed_unit_period_cycle_maximal (1/rr_qnat 2)%Q two_large_history []
    (LRHistoryPeriod 0%Q two_large_history) [] 0%Z).
  - vm_compute; easy.
  - vm_compute; easy.
  - repeat constructor; vm_compute; easy.
  - exact two_large_ordered.
  - intros r [<-|[<-|[]]]; exists 0%Z; reflexivity.
  - intros r [<-|[<-|[]]]; vm_compute; easy.
  - reflexivity.
  - reflexivity.
Qed.
Example duplicate_multi_request_owner_service tail others :
  lr_cycle_owner_service (fun id => rr_qnat (snd (two_large_requests tail id)))
    (rr_request_credit (two_large_requests tail) others 0 1 [0;1])
    (rr_qnat 1) (1/rr_qnat 2)%Q 0%Z [0;1].
Proof.
  apply (rr_original_stream_owner_service (two_large_requests tail) 2 others 1 [0;1] 0%Z 7%Z).
  - repeat constructor; simpl; intuition discriminate.
  - simpl; auto.
  - repeat constructor; simpl; lia.
  - exact two_large_ordered.
  - exact two_large_maximal.
Qed.
Example duplicate_occurrences_keep_distinct_partial_credit tail :
  (rr_request_credit (two_large_requests tail) (fun _ _ => true) 0 1 [0;1]%nat 0%nat 2 == 1)%Q /\
  (rr_request_credit (two_large_requests tail) (fun _ _ => true) 0 1 [0;1]%nat 1%nat 2 == 0)%Q.
Proof. split; reflexivity. Qed.
Print Assumptions duplicate_multi_request_owner_service.
