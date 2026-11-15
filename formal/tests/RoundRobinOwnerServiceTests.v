(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Arith Lia QArith Qminmax Lqa.
From WcetProof Require Import RoundRobinResource RoundRobinFIFO
  RoundRobinOwnerService LRDiscreteService.
Import ListNotations.
Local Open Scope nat_scope.

Example tied_virtual_arrival_admitted : rr_owner_arrivals 2 0 [0;2;4].
Proof. repeat split; auto. Qed.
Example gap_is_not_part_of_same_owner : ~ rr_owner_arrivals 2 0 [0;3].
Proof. intros [_ [H _]]; simpl in H; lia. Qed.
Example owned_units_exclude_prior_work : rr_owner_delivered [6;8] 5 = 0.
Proof. vm_compute; reflexivity. Qed.
Example partial_owner_work_before_second_completion : rr_owner_delivered [6;8] 6 = 1.
Proof. vm_compute; reflexivity. Qed.
Example previous_owner_finished_by_next_start : last [2;4] 0 <= 5.
Proof.
  apply (rr_old_owner_finished_before_next 2 0 [2;4] 0 5);
    simpl; repeat split; auto.
Qed.
Example generic_owner_contract_arbitrary_competitors others :
  exists finishes final,
    rr_fifo [(0,1);(2,1);(4,1)] others 0 1 [0;1] = Some (finishes,final) /\
    lr_cycle_owner_service (fun _ : nat => 1%Q) rr_completed_unit
      (rr_qnat 1) (1/rr_qnat 2)%Q 0%Z finishes.
Proof.
  exact (rr_unit_owner_generic_contract [0;2;4] 0 others 0 1 [0;1]
    ltac:(repeat constructor; simpl; intuition discriminate)
    ltac:(simpl; auto) ltac:(auto) tied_virtual_arrival_admitted).
Qed.
Example pending_owner_has_required_service :
  (Qmax 0 ((1#2) * (7-4-1)) <= rr_qnat (rr_owner_delivered [6%nat;8%nat] 7%nat))%Q.
Proof.
  apply (rr_owned_service_from_deadlines 2 4 [6;8] 7);
    [auto|repeat split; auto|exists 8; split; [simpl; auto|auto]].
Qed.
Print Assumptions generic_owner_contract_arbitrary_competitors.
Print Assumptions previous_owner_finished_by_next_start.
