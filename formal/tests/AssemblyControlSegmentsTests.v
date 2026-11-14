(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues
  AssemblyBackward AssemblyControlSegments AssemblyOrderSemantics AssemblyOrderValues.
Import ListNotations.
Open Scope Z_scope.
Definition control_test_initial := ValueState 0
  (register_write (fun _ => value_top) R0 (SignedInterval 3 7)) false.
Definition control_test_saved := calculate_comparison_segments control_test_initial R0 5.
Definition control_test_intervals guard := map (fun a =>
  let i := register_read (value_registers a) R0 in (interval_lower i,interval_upper i))
  (select_comparison_segments guard control_test_saved).
Example control_lt : control_test_intervals SegmentLT=[(3,4)].
Proof. vm_compute. reflexivity. Qed.
Example control_eq : control_test_intervals SegmentEQ=[(5,5)].
Proof. vm_compute. reflexivity. Qed.
Example control_gt : control_test_intervals SegmentGT=[(6,7)].
Proof. vm_compute. reflexivity. Qed.
Example control_le : control_test_intervals SegmentLE=[(3,4);(5,5)].
Proof. vm_compute. reflexivity. Qed.
Example control_ge : control_test_intervals SegmentGE=[(5,5);(6,7)].
Proof. vm_compute. reflexivity. Qed.
Example control_ne : control_test_intervals SegmentNE=[(3,4);(6,7)].
Proof. vm_compute. reflexivity. Qed.
Example control_impossible_case : select_comparison_segments SegmentLT
  (calculate_comparison_segments control_test_initial R0 3)=[].
Proof. vm_compute. reflexivity. Qed.
Example control_alias_record : calculate_comparison_segments control_test_initial SL 5 =
  calculate_comparison_segments control_test_initial R10 5.
Proof. reflexivity. Qed.
Example control_publish_agrees : backward_compare_immediate control_test_initial R0 5=
  Some (publish_comparison control_test_saved).
Proof. apply comparison_record_to_executable. Qed.
Example control_reject_pc_operand : backward_compare_immediate control_test_initial PC 5=None.
Proof. reflexivity. Qed.
Example control_wrapped_immediate a r :
  order_successors (fun _ => Some (OrderBase (LoopCompareImmediate r 4294967295))) a =
  if loop_regular r then Some (order_base_outputs (LoopCompareImmediate r 4294967295) a
    (publish_comparison (calculate_comparison_segments (order_value_core a) r (-1)))) else None.
Proof. apply comparison_record_to_order_successors. Qed.
