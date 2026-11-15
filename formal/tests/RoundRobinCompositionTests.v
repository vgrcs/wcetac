(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Arith Lia QArith.
From WcetProof Require Import LRHistory LRDiscreteService
  RoundRobinResource RoundRobinFIFO RoundRobinOwnerArrival RoundRobinOwnerIdentity
  RoundRobinComposition RoundRobinPartitionExecution RoundRobinGlobalCredits.
Import ListNotations.
Local Open Scope nat_scope.
Definition first_owner := RROwnerBlock 0 [42;7] [0;2].
Definition later_owner := RROwnerBlock 7 [99;100] [7;8].
Definition example_blocks := [first_owner;later_owner].
Definition example_history := map rr_unit_history_request [0;2;7;8].
Example computed_two_owners :
  lr_history_partition (1/rr_qnat 2)%Q example_history = map rr_block_history example_blocks.
Proof. vm_compute; reflexivity. Qed.
Example entry_conditions_derived : rr_blocks_ready 2 0 example_blocks.
Proof.
  apply (rr_computed_partition_ready 2 example_history example_blocks);
    [lia|repeat constructor; vm_compute; easy|exact computed_two_owners].
Qed.
Example complete_execution_retains_idle_arbitration :
  rr_fifo (rr_blocks_requests example_blocks) (fun _ _ => true) 0 1 [0;1] =
    Some ([2;4;8;10],[0;1]).
Proof. vm_compute; reflexivity. Qed.
Example prior_owner_not_credited_to_later_owner :
  (rr_identity_credit (rr_all_events example_blocks ([[2;4];[8;10]]%nat)) 99%nat 7 == 0)%Q /\
  (rr_identity_credit (rr_all_events example_blocks ([[2;4];[8;10]]%nat)) 42%nat 7 == 1)%Q.
Proof. vm_compute; split; reflexivity. Qed.
Example all_owners_one_execution others :
  exists grouped final,
    rr_fifo (rr_blocks_requests example_blocks) others 0 1 [0;1] = Some (concat grouped,final) /\
    Forall2 (rr_block_covered 2) example_blocks grouped /\
    forall block finishes, In (block,finishes) (combine example_blocks grouped) ->
      lr_cycle_owner_service (fun _ : nat => 1%Q)
        (rr_identity_credit (rr_all_events example_blocks grouped))
        (rr_qnat 1) (1/rr_qnat 2)%Q (Z.of_nat (rr_block_base block)) (rr_block_ids block).
Proof.
  apply (rr_computed_full_owner_contract example_history example_blocks others 1 [0;1]).
  - repeat constructor; simpl; intuition discriminate.
  - simpl; auto.
  - repeat constructor; vm_compute; easy.
  - exact computed_two_owners.
  - repeat constructor.
  - repeat constructor; simpl; intuition discriminate.
Qed.
Print Assumptions entry_conditions_derived.
Print Assumptions all_owners_one_execution.
