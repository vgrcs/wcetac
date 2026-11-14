(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues
  AssemblyValueAnalysis AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderInvariant AssemblyOrderPotential.
Import ListNotations.
Open Scope Z_scope.
Definition order_test_initial lo hi := OrderValue (ValueState 0
  (register_write (fun _ => value_top) R0 (SignedInterval lo hi)) false) None None.
Definition order_test_flags program a := option_map
  (map (fun b => (order_value_signed b,order_value_unsigned b))) (order_successors program a).
Example order_negative_signed_unsigned :
  order_test_flags (fun _ => Some (OrderBase (LoopCompareImmediate R0 1)))
    (order_test_initial (-1) (-1))=Some [(Some true,Some false)].
Proof. vm_compute. reflexivity. Qed.
Example order_positive_signed_unsigned :
  order_test_flags (fun _ => Some (OrderBase (LoopCompareImmediate R0 (-1))))
    (order_test_initial 1 1)=Some [(Some false,Some true)].
Proof. vm_compute. reflexivity. Qed.
Example order_extreme_comparison_no_subtraction_wrap :
  order_test_flags (fun _ => Some (OrderBase (LoopCompareImmediate R0 2147483647)))
    (order_test_initial (-2147483648) (-2147483648))=Some [(Some true,Some false)].
Proof. vm_compute. reflexivity. Qed.
Example order_unknown_covers_both :
  option_map (map (fun a => value_pc (order_value_core a)))
    (order_successors (fun _ => Some (OrderBranch SignedLT 12)) (order_test_initial 0 0))=
    Some [4;4;12;12].
Proof. vm_compute. reflexivity. Qed.
Example order_flags_survive_write :
  order_test_flags (fun _ => Some (OrderBase (LoopAdd R0 R0 8)))
    (OrderValue (order_value_core (order_test_initial (-1) (-1))) (Some true) (Some false))=
    Some [(Some true,Some false)].
Proof. vm_compute. reflexivity. Qed.
Example order_alias_write_preserves_flags :
  order_test_flags (fun _ => Some (OrderBase (LoopAdd SL R10 8)))
    (OrderValue (order_value_core (order_test_initial 0 0)) (Some true) (Some false))=
    Some [(Some true,Some false)].
Proof. vm_compute. reflexivity. Qed.
Example order_unsigned_cross_zero_is_unknown : order_unsigned_bounds (SignedInterval (-1) 1)=(0,4294967295).
Proof. vm_compute. reflexivity. Qed.
Example order_complementary_conditions z sl ul :
  order_condition_test SignedGE z sl ul=negb (order_condition_test SignedLT z sl ul) /\
  order_condition_test SignedGT z sl ul=negb (order_condition_test SignedLE z sl ul) /\
  order_condition_test UnsignedHS z sl ul=negb (order_condition_test UnsignedLO z sl ul) /\
  order_condition_test UnsignedHI z sl ul=negb (order_condition_test UnsignedLS z sl ul).
Proof. destruct z,sl,ul; repeat split; reflexivity. Qed.
Definition order_test_program pc :=
  if pc =? 0 then Some (OrderBranch SignedLT 4) else
  if pc =? 4 then Some (OrderBranch UnsignedHS 8) else None.
Definition order_test_row pc lo hi := OrderValue (order_relocate (order_value_core (order_test_initial lo hi)) pc) None None.
Example order_nonleast_invariant : order_check order_test_program 8 (order_test_initial 0 0)
  [order_test_row 0 (-10) 10;order_test_row 4 (-10) 10;order_test_row 8 (-10) 10]=true.
Proof. vm_compute. reflexivity. Qed.
Example order_omitted_successor_rejected : order_check order_test_program 8 (order_test_initial 0 0)
  [order_test_row 0 (-10) 10;order_test_row 8 (-10) 10]=false.
Proof. vm_compute. reflexivity. Qed.
Example order_unknown_is_not_known : order_flag_included None (Some false)=false.
Proof. reflexivity. Qed.
Example order_wrong_exit_rejected : order_check order_test_program 12 (order_test_initial 0 0)
  [order_test_row 0 (-10) 10;order_test_row 4 (-10) 10;order_test_row 8 (-10) 10]=false.
Proof. vm_compute. reflexivity. Qed.

Definition order_up_program pc :=
  if pc =? 0 then Some (OrderBase (LoopAdd R0 R0 1)) else
  if pc =? 4 then Some (OrderBase (LoopCompareImmediate R0 5)) else
  if pc =? 8 then Some (OrderBranch SignedLT 0) else None.
Definition order_up_row pc lo hi z sl ul := OrderValue (ValueState pc
  (register_write (fun _ => value_top) R0 (SignedInterval lo hi)) z) sl ul.
Definition order_up_rows :=
  [order_up_row 0 0 4 false None None;
   order_up_row 4 1 5 false None None;
   order_up_row 8 1 4 false (Some true) (Some true);
   order_up_row 8 5 5 true (Some false) (Some false);
   order_up_row 12 5 5 true (Some false) (Some false)].
Definition order_up_offsets := [(0,5);(4,5);(8,5);(12,5)].
Example order_up_value_closure : order_check order_up_program 12 (order_test_initial 0 0) order_up_rows=true.
Proof. vm_compute. reflexivity. Qed.
Example order_up_affine_count : order_potential_check order_up_program 12 (order_test_initial 0 0)
  order_up_rows [0] [(R0,-1)] order_up_offsets 5=true.
Proof. vm_compute. reflexivity. Qed.
Example order_up_understated_bound : order_potential_check order_up_program 12 (order_test_initial 0 0)
  order_up_rows [0] [(R0,-1)] order_up_offsets 4=false.
Proof. vm_compute. reflexivity. Qed.
Example order_up_wrong_coefficient : order_potential_check order_up_program 12 (order_test_initial 0 0)
  order_up_rows [0] [(R0,1)] order_up_offsets 5=false.
Proof. vm_compute. reflexivity. Qed.
