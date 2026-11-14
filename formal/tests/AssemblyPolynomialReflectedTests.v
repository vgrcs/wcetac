(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import RegisterIdentity AssemblyValues AssemblyOrderValues
 AssemblyPolynomial AssemblyPolynomialRewrite AssemblyPolynomialIdentity AssemblyPolynomialReflected
 AssemblyPolynomialReflectedSource AssemblyPolynomialTermination AssemblyPolynomialRelationalTests
 AssemblyInputProductTests.
Import ListNotations.
Open Scope Z_scope.
Definition reflected_zero := RewriteScale 0 RewriteOne.
Definition reflected_loop_witnesses := [((0,4),relational_test_remainder);((4,8),reflected_zero);
 ((8,0),reflected_zero);((8,12),reflected_zero)].
Example reflected_loop_accept flag : reflected_source_total_check relational_test_source
 (relational_test_row 0 1 1000000 flag) [0] relational_test_evidence reflected_loop_witnesses=true.
Proof. destruct flag; vm_compute; reflexivity. Qed.
Definition reflected_loop_guarantee flag := reflected_source_total_sound _ _ _ _ _ (reflected_loop_accept flag).
Definition reflected_nested_inside := PolyAdd
 (PolyMultiply (PolyAdd (PolyRegister R0) (PolyConstant (-1))) (PolyRegister R2)) (PolyRegister R1).
Definition reflected_nested_outside := PolyMultiply (PolyRegister R0) (PolyRegister R2).
Definition reflected_nested_forms := [(0,reflected_nested_outside);(4,reflected_nested_inside);
 (8,reflected_nested_inside);(12,reflected_nested_inside);(16,reflected_nested_inside);
 (20,reflected_nested_outside);(24,reflected_nested_outside);(28,reflected_nested_outside)].
Definition reflected_nested_witnesses := [((0,4),reflected_zero);((4,8),reflected_zero);
 ((8,12),reflected_zero);((12,4),reflected_zero);((12,16),reflected_zero);
 ((16,20),RewriteInterval (PolyRegister R1));((20,24),reflected_zero);
 ((24,0),reflected_zero);((24,28),reflected_zero)].
Definition reflected_nested_evidence (flag : bool) := PolynomialTotalEvidence
 (if flag then input_rows_1 else input_rows_0) reflected_nested_forms 15 input_ranks 6.
Example reflected_nested_accept flag : reflected_source_total_check input_source (input_initial flag) [4]
 (reflected_nested_evidence flag) reflected_nested_witnesses=true.
Proof. destruct flag; vm_compute; reflexivity. Qed.
Definition reflected_nested_guarantee flag := reflected_source_total_sound _ _ _ _ _ (reflected_nested_accept flag).
Example reflected_alias_identity : polynomial_identity_check (PolyMultiply (PolyRegister SL) (PolyRegister FP))
 (PolyMultiply (PolyRegister R11) (PolyRegister R10))=true.
Proof. vm_compute; reflexivity. Qed.
Example reflected_false_identity : polynomial_identity_check (PolyRegister R0)
 (PolyAdd (PolyRegister R0) (PolyConstant 1))=false.
Proof. vm_compute; reflexivity. Qed.
Example reflected_missing_branch : reflected_source_total_check relational_test_source
 (relational_test_row 0 1 1000000 false) [0] relational_test_evidence
 [((0,4),relational_test_remainder);((4,8),reflected_zero);((8,0),reflected_zero)]=false.
Proof. vm_compute; reflexivity. Qed.
Example reflected_wrong_remainder : reflected_source_total_check relational_test_source
 (relational_test_row 0 1 1000000 false) [0] relational_test_evidence
 [((0,4),reflected_zero);((4,8),reflected_zero);((8,0),reflected_zero);((8,12),reflected_zero)]=false.
Proof. vm_compute; reflexivity. Qed.
Example reflected_count_no_progress : reflected_source_count_check relational_test_source
 (relational_test_row 0 1 1000000 false) [0] relational_test_no_progress reflected_loop_witnesses=true.
Proof. vm_compute; reflexivity. Qed.
Example reflected_total_needs_progress : reflected_source_total_check relational_test_source
 (relational_test_row 0 1 1000000 false) [0] relational_test_no_progress reflected_loop_witnesses=false.
Proof. vm_compute; reflexivity. Qed.
