(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import String ZArith.
From WcetProof Require Import AssemblyProductSource.
Open Scope string_scope.
Open Scope Z_scope.
Definition product_test_source := "outer:;add r1,r2,#0;inner:;sub r1,r1,#1;cmp r1,#0;bgt inner;sub r0,r0,#1;cmp r0,#0;bgt outer".
Example product_shape_accepted : product_source_admit product_test_source=true.
Proof. vm_compute. reflexivity. Qed.
Example product_box_accepted : product_input_check product_test_source 1 3 1 5 15=true.
Proof. vm_compute. reflexivity. Qed.
Definition product_box_guarantee := product_checked_source_bound _ _ _ _ _ _ product_box_accepted.
Example product_all_positive_word_inputs : product_input_check product_test_source 1 2147483647 1 2147483647 4611686014132420609=true.
Proof. vm_compute. reflexivity. Qed.
Definition product_word_range_guarantee := product_checked_source_bound _ _ _ _ _ _ product_all_positive_word_inputs.
Example product_bad_bound : product_input_check product_test_source 1 3 1 5 14=false.
Proof. vm_compute. reflexivity. Qed.
Example product_zero_outer_rejected : product_input_check product_test_source 0 3 1 5 15=false.
Proof. vm_compute. reflexivity. Qed.
Example product_zero_limit_rejected : product_input_check product_test_source 1 3 0 5 15=false.
Proof. vm_compute. reflexivity. Qed.
Example product_outside_word_range : product_input_check product_test_source 1 2147483648 1 5 10737418240=false.
Proof. vm_compute. reflexivity. Qed.
Example product_modified_reset_rejected : product_source_admit
 "outer:;add r1,r2,#1;inner:;sub r1,r1,#1;cmp r1,#0;bgt inner;sub r0,r0,#1;cmp r0,#0;bgt outer"=false.
Proof. vm_compute. reflexivity. Qed.
Example product_modified_guard_rejected : product_source_admit
 "outer:;add r1,r2,#0;inner:;sub r1,r1,#1;cmp r1,#0;bge inner;sub r0,r0,#1;cmp r0,#0;bgt outer"=false.
Proof. vm_compute. reflexivity. Qed.
