(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Arith Lia QArith.
From WcetProof Require Import RoundRobinFIFO RoundRobinHistoryUnits
  RoundRobinUnitAccounting RoundRobinResource LRUnitService.
Import ListNotations.
Local Open Scope nat_scope.
Definition mixed_requests := [(0,3);(1,2);(10,1)].
Example mixed_original_execution :
  rr_fifo mixed_requests (fun _ _ => true) 0 1 [0;1] = Some ([6;10;12],[0;1]).
Proof. reflexivity. Qed.
Example mixed_expanded_execution :
  rr_fifo (rr_expand_requests mixed_requests) (fun _ _ => true) 0 1 [0;1] =
    Some ([2;4;6;8;10;12],[0;1]).
Proof. reflexivity. Qed.
Example whole_history_has_checked_accounting :
  exists groups,
    rr_fifo (rr_expand_requests mixed_requests) (fun _ _ => true) 0 1 [0;1] =
      Some (concat groups,[0;1]) /\
    rr_grouped_observations 0 mixed_requests [6;10;12] groups /\
    Forall2 (fun request units => length units = snd request) mixed_requests groups /\
    unit_accounting (fun units => rr_qnat (length units)) rr_group_credit groups /\
    unit_fifo (fun units => rr_qnat (length units)) rr_group_credit groups.
Proof.
  destruct (rr_history_unit_expansion mixed_requests (fun _ _ => true) 0 1 [0;1]
    [6;10;12] [0;1] ltac:(repeat constructor; simpl; lia)
    ltac:(repeat constructor; simpl; intuition discriminate) ltac:(simpl; auto)
    mixed_original_execution) as [groups [Hrun Hobs]].
  exists groups. split; [exact Hrun|]. split; [exact Hobs|].
  split; [eapply rr_grouped_sizes; exact Hobs|].
  split; [apply rr_group_accounting|eapply rr_grouped_fifo; exact Hobs].
Qed.
Example partial_work_is_preserved :
  (rr_group_credit [2;4;6]%nat 3 == 1)%Q /\
  (rr_group_credit [8;10]%nat 3 == 0)%Q /\
  (rr_group_credit [2;4;6]%nat 6 == 3)%Q.
Proof. repeat split; reflexivity. Qed.
Example full_credit_implies_actual_completion time :
  (rr_group_credit [2;4;6]%nat time == 3)%Q -> (rr_qnat 6 <= time)%Q.
Proof.
  change ((rr_group_credit [2;4;6]%nat time == rr_qnat (length [2;4;6]%nat))%Q -> (rr_qnat 6 <= time)%Q).
  apply rr_group_full_credit_departure; [discriminate|reflexivity].
Qed.
Print Assumptions whole_history_has_checked_accounting.
Print Assumptions full_credit_implies_actual_completion.
