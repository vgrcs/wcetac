(* SPDX-License-Identifier: BSD-3-Clause
   Broad boxes require symbolic identities; endpoint comparisons lose them. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues
 AssemblyAffinePotential AssemblyPolynomial AssemblyPolynomialRewrite.
Import ListNotations.
Open Scope Z_scope.
Definition rewrite_test_row := ValueState 0
 (register_write (register_write (fun _ => value_top) R3 (SignedInterval 1 1000000))
 R4 (SignedInterval 1 1000000)) false.
Definition rewrite_test_product := PolyMultiply (PolyRegister R3) (PolyRegister R4).
Definition rewrite_test_remainder := RewriteInterval (PolyAdd (PolyRegister R4) (PolyConstant (-1))).
Example rewrite_checked_remainder : polynomial_rewrite_check rewrite_test_row rewrite_test_remainder=true.
Proof. vm_compute; reflexivity. Qed.
Example rewrite_checked_nonwrap : affine_nonwrap rewrite_test_row R3 (-1)=true.
Proof. vm_compute; reflexivity. Qed.
Lemma rewrite_product_identity : polynomial_rewrite_identity rewrite_test_product
 (polynomial_substitute rewrite_test_product R3 (polynomial_shift_expression R3 (-1)))
 1 rewrite_test_remainder.
Proof. intro regs; cbn; ring. Qed.
Theorem rewrite_product_actual_decrement program s t :
 program 0=Some (LoopSub R3 R3 1) -> value_gamma rewrite_test_row s -> loop_step program s t ->
 polynomial_eval rewrite_test_product (loop_registers t)+1<=polynomial_eval rewrite_test_product (loop_registers s).
Proof.
 intros Hi Hg Hstep; eapply polynomial_sub_step_weakening with
 (a:=rewrite_test_row) (witness:=rewrite_test_remainder); eauto using
 rewrite_product_identity,rewrite_checked_remainder,rewrite_checked_nonwrap.
Qed.
Example independent_endpoint_rule_fails :
 (snd (polynomial_bounds rewrite_test_product
 (register_write (value_registers rewrite_test_row) R3 (SignedInterval 0 999999)))+1 <=?
 fst (polynomial_bounds rewrite_test_product (value_registers rewrite_test_row)))=false.
Proof. vm_compute; reflexivity. Qed.
Definition rewrite_test_bad_row := ValueState 0
 (register_write (value_registers rewrite_test_row) R3 (SignedInterval word_minimum word_minimum)) false.
Example wrapping_update_is_not_admitted : affine_nonwrap rewrite_test_bad_row R3 (-1)=false.
Proof. vm_compute; reflexivity. Qed.
Example negative_weight_is_not_admitted : polynomial_rewrite_check rewrite_test_row
 (RewriteScale (-1) RewriteOne)=false.
Proof. vm_compute; reflexivity. Qed.
Example negative_remainder_is_not_admitted : polynomial_rewrite_check rewrite_test_row
 (RewriteInterval (PolyAdd (PolyRegister R4) (PolyConstant (-2))))=false.
Proof. vm_compute; reflexivity. Qed.
(* These are algebraic identities for arbitrary registers, not annotations
   hardcoded to a recognized source program. *)
Definition rewrite_nested := PolyAdd
 (PolyMultiply (PolyAdd (PolyRegister R0) (PolyConstant (-1))) (PolyRegister R2)) (PolyRegister R1).
Example rewrite_nested_tick : polynomial_rewrite_identity rewrite_nested
 (polynomial_substitute rewrite_nested R1 (polynomial_shift_expression R1 (-1)))
 1 (RewriteScale 0 RewriteOne).
Proof. intro regs; cbn; ring. Qed.
Example rewrite_nested_reset : polynomial_rewrite_identity
 (PolyMultiply (PolyRegister R0) (PolyRegister R2))
 (polynomial_substitute rewrite_nested R1 (polynomial_shift_expression R2 0))
 0 (RewriteScale 0 RewriteOne).
Proof. intro regs; cbn; ring. Qed.
Example product_nonnegative_witness : polynomial_rewrite_check rewrite_test_row
 (RewriteProduct (RewriteInterval (PolyRegister R3)) (RewriteInterval (PolyRegister R4)))=true.
Proof. vm_compute; reflexivity. Qed.
Example false_identity_cannot_certify_two_ticks :
 ~ polynomial_rewrite_identity rewrite_nested
 (polynomial_substitute rewrite_nested R1 (polynomial_shift_expression R1 (-1)))
 2 (RewriteScale 0 RewriteOne).
Proof. intro H; specialize (H (fun _ => 0)); vm_compute in H; discriminate. Qed.
