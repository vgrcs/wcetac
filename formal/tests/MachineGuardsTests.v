(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineGuards.
Import ListNotations.
Open Scope Z_scope.

Example guard_signed_lt_projects_both_operands :
  guard_project_signed GuardLT (SignedInterval 0 2) (SignedInterval 0 2) =
    Some (SignedInterval 0 1,SignedInterval 1 2).
Proof. vm_compute; reflexivity. Qed.
Example guard_signed_gt_projects_both_operands :
  guard_project_signed GuardGT (SignedInterval 0 2) (SignedInterval 0 2) =
    Some (SignedInterval 1 2,SignedInterval 0 1).
Proof. vm_compute; reflexivity. Qed.
Example guard_signed_eq_meets_operands :
  guard_project_signed GuardEQ (SignedInterval (-2) 2) (SignedInterval 1 4) =
    Some (SignedInterval 1 2,SignedInterval 1 2).
Proof. vm_compute; reflexivity. Qed.
Example guard_impossible_equal_is_not_unrestricted :
  guard_project_signed GuardEQ (SignedInterval (-2) 0) (SignedInterval 1 4) = None.
Proof. vm_compute; reflexivity. Qed.
Example guard_strict_upper_word_does_not_wrap :
  guard_project_signed GuardLT (SignedInterval 2147483647 2147483647)
    (SignedInterval 2147483647 2147483647) = None.
Proof. vm_compute; reflexivity. Qed.
Example guard_strict_lower_word_does_not_wrap :
  guard_project_signed GuardGT (SignedInterval (-2147483648) (-2147483648))
    (SignedInterval (-2147483648) (-2147483648)) = None.
Proof. vm_compute; reflexivity. Qed.
Example guard_projection_product_can_forget_correlation :
  interval_gamma (SignedInterval 0 1) 1 /\ interval_gamma (SignedInterval 1 2) 1 /\
  ~ machine_signed_holds GuardLT 1 1.
Proof. vm_compute; intuition discriminate. Qed.

Definition guard_test_file : register_file signed_interval := fun _ => SignedInterval 0 2.
Definition guard_test_snapshot result key :=
  option_map (option_map (fun projection : guard_projection => projection key)) result.

Example guard_execution_records_left_restriction :
  guard_test_snapshot (guard_execute_signed GuardLT guard_test_file R0 (MachineRegister R1)) 0%nat =
    Some (Some (GuardInterval (SignedInterval 0 1))).
Proof. vm_compute; reflexivity. Qed.
Example guard_execution_records_right_restriction :
  guard_test_snapshot (guard_execute_signed GuardLT guard_test_file R0 (MachineRegister R1)) 1%nat =
    Some (Some (GuardInterval (SignedInterval 1 2))).
Proof. vm_compute; reflexivity. Qed.
Example guard_unrelated_register_is_unrestricted :
  guard_test_snapshot (guard_execute_signed GuardLT guard_test_file R0 (MachineRegister R1)) 2%nat =
    Some (Some GuardAbsent).
Proof. vm_compute; reflexivity. Qed.
Example guard_constant_is_checked_without_enumerating_interval :
  guard_test_snapshot (guard_execute_signed GuardLT
    (fun _ => SignedInterval (-2147483648) 2147483647) R0 (MachineConstant 2147483647)) 0%nat =
    Some (Some (GuardInterval (SignedInterval (-2147483648) 2147483646))).
Proof. vm_compute; reflexivity. Qed.
Example guard_constant_backward_membership_can_fail :
  guard_backward_constant guard_empty_projection 7 (SignedInterval 0 6) 0%nat = GuardEmpty.
Proof. vm_compute; reflexivity. Qed.
Example guard_alias_strict_comparison_is_infeasible :
  guard_test_snapshot (guard_execute_signed GuardLT guard_test_file SL (MachineRegister R10)) 10%nat = Some None.
Proof. vm_compute; reflexivity. Qed.
Example guard_alias_equality_retains_value :
  guard_test_snapshot (guard_execute_signed GuardEQ guard_test_file SL (MachineRegister R10)) 10%nat =
    Some (Some (GuardInterval (SignedInterval 0 2))).
Proof. vm_compute; reflexivity. Qed.
Example guard_pc_comparison_remains_unsupported :
  guard_execute_signed GuardEQ guard_test_file PC (MachineConstant 4) = None.
Proof. vm_compute; reflexivity. Qed.
Example guard_pc_rhs_comparison_remains_unsupported :
  guard_execute_signed GuardEQ guard_test_file R0 (MachineRegister R15) = None.
Proof. vm_compute; reflexivity. Qed.
Example guard_cpsr_numeric_comparison_remains_unsupported :
  guard_execute_signed GuardEQ guard_test_file CPSR (MachineConstant 4) = None.
Proof. vm_compute; reflexivity. Qed.
Example guard_bad_interval_is_unknown_not_infeasible :
  guard_execute_signed GuardEQ (fun _ => SignedInterval 2 1) R0 (MachineConstant 1) = None.
Proof. vm_compute; reflexivity. Qed.

Definition guard_eq_zero := guard_register_projection R0 (SignedInterval 0 0).
Definition guard_possible_empty := MachineSignedControl None (Some guard_eq_zero) (Some guard_empty_projection).
Example guard_ge_union_drops_constraint_missing_from_feasible_gt :
  option_map (fun p => p 0%nat) (guard_select PredicateGE guard_possible_empty) = Some GuardAbsent.
Proof. vm_compute; reflexivity. Qed.
Example guard_ge_retains_constraint_if_other_relation_impossible :
  option_map (fun p => p 0%nat)
    (guard_select PredicateGE (MachineSignedControl None (Some guard_eq_zero) None)) =
    Some (GuardInterval (SignedInterval 0 0)).
Proof. vm_compute; reflexivity. Qed.
Example guard_join_empty_map_is_not_empty_set :
  guard_projection_join guard_eq_zero guard_empty_projection 0%nat = GuardAbsent.
Proof. vm_compute; reflexivity. Qed.
Example guard_alias_write_forgets_saved_constraint :
  guard_forget SL (guard_register_projection R10 (SignedInterval 0 0)) 10%nat = GuardAbsent.
Proof. vm_compute; reflexivity. Qed.
Example guard_write_forgetting_retains_other_constraints :
  guard_forget SL guard_eq_zero 0%nat = GuardInterval (SignedInterval 0 0).
Proof. vm_compute; reflexivity. Qed.

Definition guard_three_relations := guard_compare_control guard_empty_projection R0 (MachineConstant 1)
  (SignedInterval 0 2) (SignedInterval 1 1).
Example guard_ne_joins_less_and_greater_projections :
  option_map (fun p => p 0%nat) (guard_select PredicateNE guard_three_relations) =
    Some (GuardInterval (SignedInterval 0 2)).
Proof. vm_compute; reflexivity. Qed.
Example guard_eq_retains_only_equal_projection :
  option_map (fun p => p 0%nat) (guard_select PredicateEQ guard_three_relations) =
    Some (GuardInterval (SignedInterval 1 1)).
Proof. vm_compute; reflexivity. Qed.
Example guard_all_signed_predicates_have_exact_complements :
  forall predicate relation,
    guard_predicate_relation (guard_predicate_complement predicate) relation =
      negb (guard_predicate_relation predicate relation).
Proof. apply guard_complement_partition. Qed.

Print Assumptions guard_source_lt_is_calculated.
Print Assumptions guard_execute_signed_contains.
Print Assumptions guard_execute_signed_infeasible.
Print Assumptions guard_complementary_routes_cover.
