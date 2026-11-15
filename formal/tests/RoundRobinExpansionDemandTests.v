(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Arith Lia QArith.
From WcetProof Require Import LRIntervalDemand LRCycleBusy LRDiscreteService
  RoundRobinResource RoundRobinFIFO RoundRobinOwnerService RoundRobinHistoryUnits
  RoundRobinExpansionDemand RoundRobinUnitAccounting.
Import ListNotations.
Local Open Scope nat_scope.
Definition boundary_requests := [(0,2);(4,1);(7,2)].
Example expansion_keeps_tied_owner :
  rr_select_requests 0%Q 5%Q boundary_requests = [(0,2);(4,1)] /\
  rr_select_requests 0%Q 5%Q (rr_expand_requests boundary_requests) = [(0,1);(0,1);(4,1)].
Proof. split; reflexivity. Qed.
Example expansion_preserves_demand_before_and_at_tie :
  (lr_interval_demand (rr_natural_history boundary_requests) 0 3 == 2)%Q /\
  (lr_interval_demand (rr_natural_history (rr_expand_requests boundary_requests)) 0 3 == 2)%Q /\
  (lr_interval_demand (rr_natural_history boundary_requests) 0 4 == 3)%Q /\
  (lr_interval_demand (rr_natural_history (rr_expand_requests boundary_requests)) 0 4 == 3)%Q.
Proof. repeat split; reflexivity. Qed.
Example all_maximal_boundaries_preserved lo hi :
  lr_cycle_maximal (1#2) (rr_natural_history (rr_expand_requests boundary_requests)) lo hi <->
  lr_cycle_maximal (1#2) (rr_natural_history boundary_requests) lo hi.
Proof. apply rr_expansion_cycle_maximal. Qed.
Example duplicate_request_occurrences_are_not_removed :
  rr_select_requests 0%Q 0%Q (rr_expand_requests [(0,2);(0,2)]) = repeat (0,1) 4.
Proof. reflexivity. Qed.

Example grouped_service_from_actual_rr_execution :
  lr_cycle_owner_service (fun units => rr_qnat (length units)) rr_group_credit
    (rr_qnat 1) (1/rr_qnat 2)%Q 0%Z [[2;4];[6]].
Proof.
  destruct (rr_unit_owner_generic_contract [0;0;1] 0 (fun _ _ => true) 0 1 [0;1]
    ltac:(repeat constructor; simpl; intuition discriminate)
    ltac:(simpl; auto) ltac:(lia) ltac:(repeat split; simpl; lia))
    as [finishes [final [Hrun Hservice]]].
  vm_compute in Hrun. inversion Hrun; subst.
  apply rr_group_owner_service. exact Hservice.
Qed.
Print Assumptions all_maximal_boundaries_preserved.
Print Assumptions grouped_service_from_actual_rr_execution.
