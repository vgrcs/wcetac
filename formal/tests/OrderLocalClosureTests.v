(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import Invariant RegisterIdentity Word32 AssemblyValues AssemblyOrderValues
 AssemblyOrderSemantics OrderLocalClosure.
Import ListNotations.
Open Scope Z_scope.
Definition closure_value pc lo hi signed :=
 OrderValue (ValueState pc (fun _=>SignedInterval lo hi) false) signed (Some false).
Definition closure_loop_program pc := if pc =? 0 then Some (OrderBranch SignedGT 0) else None.
Definition closure_problem := OrderLocalProblem closure_loop_program 4 (closure_value 0 0 0 (Some false)).
Definition closure_evidence row refs : invariant_evidence order_value :=
 {| annotation_count := 1; entry_reference := 0;
 annotation_at := fun i=>if Nat.eqb i 0 then Some row else None;
 coverage_at := fun i=>if Nat.eqb i 0 then Some refs else None |}.
Example self_loop_closure_without_count_bound : order_local_check closure_problem
 (closure_evidence (closure_value 0 0 0 (Some false)) [Some 0%nat]) = true.
Proof. vm_compute; reflexivity. Qed.
Example sound_nonleast_invariant : order_local_check closure_problem
 (closure_evidence (closure_value 0 (-10) 10 (Some false)) [Some 0%nat]) = true.
Proof. vm_compute; reflexivity. Qed.
Example omitted_backedge_fails : order_local_check closure_problem
 (closure_evidence (closure_value 0 0 0 (Some false)) []) = false.
Proof. vm_compute; reflexivity. Qed.
Example out_of_bounds_coverage_fails : order_local_check closure_problem
 (closure_evidence (closure_value 0 0 0 (Some false)) [Some 1%nat]) = false.
Proof. vm_compute; reflexivity. Qed.
Example initial_inclusion_required : order_local_check closure_problem
 (closure_evidence (closure_value 0 1 10 (Some false)) [Some 0%nat]) = false.
Proof. vm_compute; reflexivity. Qed.
Example missing_instruction_is_not_exit : order_local_check
 (OrderLocalProblem (fun _=>None) 4 (closure_value 0 0 0 (Some false)))
 (closure_evidence (closure_value 0 0 0 (Some false)) []) = false.
Proof. vm_compute; reflexivity. Qed.
Definition closure_split_evidence refs : invariant_evidence order_value :=
 {| annotation_count := 2; entry_reference := 0;
 annotation_at := fun i=>match i with
  | O=>Some (closure_value 0 (-10) 10 None)
  | S O=>Some (closure_value 4 (-10) 10 None) | _=>None end;
 coverage_at := fun i=>match i with O=>Some refs | S O=>Some [] | _=>None end |}.
Example complementary_outcomes_covered : order_local_check closure_problem
 (closure_split_evidence [Some 0%nat;Some 1%nat]) = true.
Proof. vm_compute; reflexivity. Qed.
Example omitted_complementary_outcome_fails : order_local_check closure_problem
 (closure_split_evidence [Some 0%nat]) = false.
Proof. vm_compute; reflexivity. Qed.
Example false_infeasibility_fails : order_local_check closure_problem
 (closure_split_evidence [Some 0%nat;None]) = false.
Proof. vm_compute; reflexivity. Qed.
Example one_visit_per_annotation :
 invariant_annotation_visits (check_invariant_with_work order_local_interface closure_problem
 (closure_split_evidence [Some 0%nat;Some 1%nat])) = 2%nat /\
 invariant_coverage_visits (check_invariant_with_work order_local_interface closure_problem
 (closure_split_evidence [Some 0%nat;Some 1%nat])) = 2%nat.
Proof. vm_compute; split; reflexivity. Qed.
