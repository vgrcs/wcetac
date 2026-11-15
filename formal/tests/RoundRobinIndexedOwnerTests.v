(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Arith Lia QArith.
From WcetProof Require Import LRDiscreteService RoundRobinResource RoundRobinFIFO
  RoundRobinOwnerService RoundRobinHistoryUnits RoundRobinObservedFIFO
  RoundRobinUnitAccounting RoundRobinRequestCredits RoundRobinIndexedOwner.
Import ListNotations.
Local Open Scope nat_scope.
Definition indexed_multi_stream (tail : nat -> nat*nat) k :=
  match k with 0 => (0,2) | 1 => (1,1) | S (S j) => tail j end.

Example indexed_multi_owner_service tail others :
  lr_cycle_owner_service (fun id => rr_qnat (snd (indexed_multi_stream tail id)))
    (rr_request_credit (indexed_multi_stream tail) others 0 1 [0;1])
    (rr_qnat 1) (1/rr_qnat 2)%Q 0%Z [0;1].
Proof.
  assert (Hnd : NoDup [0;1]) by (repeat constructor; simpl; intuition discriminate).
  assert (Hin : In 1 [0;1]) by (simpl; auto).
  assert (Hp : Forall (fun r => 0 < snd r) [(0,2);(1,1)]) by (repeat constructor; simpl; lia).
  destruct (rr_fifo_completion [(0,2);(1,1)] others 0 1 [0;1] (rr_qnat 0)
    Hnd Hin ltac:(apply Qle_refl)) as [finishes [final [Hrun [_ _]]]].
  destruct (rr_observed_fifo_from_execution _ _ _ _ _ _ _ Hp Hnd Hin Hrun)
    as [groups [Hobs Hgroups]].
  pose proof (rr_observed_fifo_expanded _ _ _ _ _ _ _ Hp Hobs) as Hexpanded.
  destruct (rr_unit_owner_generic_contract [0;0;1] 0 others 0 1 [0;1]
    Hnd Hin ltac:(lia) ltac:(repeat split; simpl; lia))
    as [uf [lastorder [Hunit Hservice]]].
  change (rr_fifo [(0,1);(0,1);(1,1)] others 0 1 [0;1] = Some (concat groups,final)) in Hexpanded.
  change (rr_fifo [(0,1);(0,1);(1,1)] others 0 1 [0;1] = Some (uf,lastorder)) in Hunit.
  rewrite Hexpanded in Hunit. inversion Hunit; subst uf lastorder.
  assert (Hall : rr_owner_groups groups [0;1] = groups).
  { assert (Hl : length groups = 2).
    { pose proof (rr_grouped_sizes _ _ _ _ Hgroups) as Hs.
      apply Forall2_length in Hs. simpl in Hs. lia. }
    destruct groups as [|g [|h [|extra rest]]]; simpl in Hl; try discriminate; reflexivity. }
  eapply (rr_indexed_owner_service (indexed_multi_stream tail) others 0 1 [0;1]
    2 groups final finishes [0;1] (rr_qnat 1) (1/rr_qnat 2)%Q 0%Z).
  - exact Hobs.
  - exact Hgroups.
  - repeat constructor; lia.
  - rewrite Hall; exact Hservice.
Qed.
Print Assumptions indexed_multi_owner_service.
