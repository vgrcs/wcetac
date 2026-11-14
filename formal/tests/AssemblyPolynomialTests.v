(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List String ZArith Bool.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValues AssemblyOrderValues
 AssemblyPolynomial AssemblyPolynomialPotential AssemblyPolynomialTermination AssemblyPolynomialSource.
Import ListNotations.
Open Scope Z_scope.
Open Scope string_scope.
Definition poly_test_row pc lo hi := OrderValue (ValueState pc
 (register_write (register_write (fun _ => value_top) R3 (SignedInterval lo hi))
 R4 (SignedInterval 2 3)) false) None None.
Definition poly_test_product := PolyMultiply (PolyRegister R3) (PolyRegister R4).
Definition poly_test_forms := [(0,poly_test_product);(4,poly_test_product)].
Definition poly_test_evidence := PolynomialTotalEvidence
 [poly_test_row 0 2 2;poly_test_row 4 1 1] poly_test_forms 6 [(0,0);(4,0)] 0.
Example polynomial_general_source_accept : polynomial_source_total_check "sub r3,r3,#1"
 (poly_test_row 0 2 2) [0] poly_test_evidence=true.
Proof. vm_compute; reflexivity. Qed.
Definition polynomial_general_source_guarantee := polynomial_source_total_sound _ _ _ _ polynomial_general_source_accept.
Example polynomial_bad_bound : polynomial_source_total_check "sub r3,r3,#1"
 (poly_test_row 0 2 2) [0] (PolynomialTotalEvidence
 [poly_test_row 0 2 2;poly_test_row 4 1 1] poly_test_forms 5 [(0,0);(4,0)] 0)=false.
Proof. vm_compute; reflexivity. Qed.
Example polynomial_missing_successor : polynomial_source_total_check "sub r3,r3,#1"
 (poly_test_row 0 2 2) [0] (PolynomialTotalEvidence
 [poly_test_row 0 2 2] poly_test_forms 6 [(0,0);(4,0)] 0)=false.
Proof. vm_compute; reflexivity. Qed.
Example polynomial_wrong_direction : polynomial_source_total_check "add r3,r3,#1"
 (poly_test_row 0 2 2) [0] (PolynomialTotalEvidence
 [poly_test_row 0 2 2;poly_test_row 4 3 3] poly_test_forms 6 [(0,0);(4,0)] 0)=false.
Proof. vm_compute; reflexivity. Qed.
Example polynomial_pc_rejected : polynomial_valid (PolyRegister PC)=false.
Proof. reflexivity. Qed.
Example polynomial_signed_bounds : polynomial_bounds
 (PolyMultiply (PolyAdd (PolyRegister R3) (PolyConstant (-4))) (PolyRegister R4))
 (value_registers (order_value_core (poly_test_row 0 2 2))) = (-6,-4).
Proof. vm_compute; reflexivity. Qed.
Example polynomial_wrap_not_integer : polynomial_source_total_check "sub r3,r3,#1"
 (poly_test_row 0 (-2147483648) (-2147483648)) [0]
 (PolynomialTotalEvidence [poly_test_row 0 (-2147483648) (-2147483648);
 poly_test_row 4 (-2147483649) (-2147483649)]
 [(0,PolyConstant 1);(4,PolyConstant 0)] 1 [(0,0);(4,0)] 0)=false.
Proof. vm_compute; reflexivity. Qed.
Example polynomial_alias_semantics regs :
 polynomial_eval (PolyMultiply (PolyRegister SL) (PolyRegister FP)) regs =
 polynomial_eval (PolyMultiply (PolyRegister R10) (PolyRegister R11)) regs.
Proof. reflexivity. Qed.
Example polynomial_count_ignores_rank : polynomial_source_count_check "sub r3,r3,#1"
 (poly_test_row 0 2 2) [0] (PolynomialTotalEvidence
 [poly_test_row 0 2 2;poly_test_row 4 1 1] poly_test_forms 6 [] (-1))=true.
Proof. vm_compute; reflexivity. Qed.
Example polynomial_total_requires_rank : polynomial_source_total_check "sub r3,r3,#1"
 (poly_test_row 0 2 2) [0] (PolynomialTotalEvidence
 [poly_test_row 0 2 2;poly_test_row 4 1 1] poly_test_forms 6 [] (-1))=false.
Proof. vm_compute; reflexivity. Qed.
