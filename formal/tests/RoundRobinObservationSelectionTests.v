(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import RoundRobinObservationSelection.
Import ListNotations.
Local Open Scope nat_scope.
Definition selection_requests := [(0,2);(0,1);(5,2)].
Definition selection_groups := [[2;4];[6];[8;10]].
Example shared_arrival_selects_both_original_occurrences :
  rr_selected_groups (fun a => Nat.leb a 0) selection_requests selection_groups = [[2;4];[6]].
Proof. reflexivity. Qed.
Example shared_arrival_selects_exact_units :
  rr_selected_units (fun a => Nat.leb a 0) selection_requests (concat selection_groups) = [2;4;6].
Proof. reflexivity. Qed.
Example any_arrival_filter_preserves_grouping accept :
  rr_selected_units accept selection_requests (concat selection_groups) =
    concat (rr_selected_groups accept selection_requests selection_groups).
Proof. apply rr_expanded_observation_selection; repeat constructor. Qed.
Example middle_component_with_repeated_values :
  rr_zip_selected (fun a => Nat.eqb a 3) ([0;0]++[3;3]++[7;7])
    ([10;20]++[30;40]++[50;60]) = [30;40].
Proof. apply rr_selected_component; reflexivity. Qed.
Example wrong_occurrence_cannot_replace_selected_completion :
  rr_zip_selected (fun a => Nat.eqb a 3) [0;0;3;3;7;7] [10;20;30;40;50;60] <> [20;40].
Proof. discriminate. Qed.
Print Assumptions any_arrival_filter_preserves_grouping.
Print Assumptions middle_component_with_repeated_values.
