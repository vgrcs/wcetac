(* SPDX-License-Identifier: BSD-3-Clause
   Calculated interval preimages and their propagation through stored controls. *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues
  AssemblyBackward AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderInvariant.
Import ListNotations.
Open Scope Z_scope.
Definition back_test_initial r lo hi := OrderValue (ValueState 0
  (register_write (fun _ => value_top) r (SignedInterval lo hi)) false) None None.
Definition back_test_follow ins a := match order_successors (fun _ => Some ins) a with
  | None => [] | Some xs => xs end.
Definition back_test_rows r xs := map (fun a =>
  let v := order_value_core a in let i := register_read (value_registers v) r in
  (value_pc v,interval_lower i,interval_upper i,order_value_signed a,order_value_unsigned a)) xs.
Definition back_test_cmp := back_test_follow (OrderBase (LoopCompareImmediate R0 5))
  (back_test_initial R0 3 7).
Example backward_three_segments : back_test_rows R0 back_test_cmp =
  [(4,5,5,Some false,Some false);(4,3,4,Some true,Some true);(4,6,7,Some false,Some false)].
Proof. vm_compute. reflexivity. Qed.
Example backward_branch_restricts_register : back_test_rows R0
  (flat_map (back_test_follow (OrderBranch SignedLT 20)) back_test_cmp) =
  [(8,5,5,Some false,Some false);(20,3,4,Some true,Some true);(8,6,7,Some false,Some false)].
Proof. vm_compute. reflexivity. Qed.
Example backward_complement_selects_other_segments : back_test_rows R0
  (flat_map (back_test_follow (OrderBranch SignedGE 20)) back_test_cmp) =
  [(20,5,5,Some false,Some false);(8,3,4,Some true,Some true);(20,6,7,Some false,Some false)].
Proof. vm_compute. reflexivity. Qed.
Definition back_test_written := flat_map (back_test_follow (OrderBase (LoopAdd R0 R0 10))) back_test_cmp.
Example backward_write_does_not_restore_old_operand : back_test_rows R0
  (flat_map (back_test_follow (OrderBranch SignedLT 20)) back_test_written) =
  [(12,15,15,Some false,Some false);(20,13,14,Some true,Some true);(12,16,17,Some false,Some false)].
Proof. vm_compute. reflexivity. Qed.
Example backward_unsigned_word_segments : back_test_rows R0
  (back_test_follow (OrderBase (LoopCompareImmediate R0 5)) (back_test_initial R0 (-2) 7)) =
  [(4,5,5,Some false,Some false);(4,-2,-1,Some true,Some false);
   (4,0,4,Some true,Some true);(4,6,7,Some false,Some false)].
Proof. vm_compute. reflexivity. Qed.
Example backward_alias_restriction : back_test_rows R10
  (back_test_follow (OrderBase (LoopCompareImmediate SL 5)) (back_test_initial R10 3 7)) =
  [(4,5,5,Some false,Some false);(4,3,4,Some true,Some true);(4,6,7,Some false,Some false)].
Proof. vm_compute. reflexivity. Qed.
Example backward_empty_preimage : backward_condition_segment
  (order_value_core (back_test_initial R0 5 7)) R0 BackwardLT 5=None.
Proof. vm_compute. reflexivity. Qed.
Example backward_minimum_no_underflow : backward_condition_segment
  (order_value_core (back_test_initial R0 word_minimum word_maximum)) R0 BackwardLT word_minimum=None.
Proof. vm_compute. reflexivity. Qed.
Example backward_maximum_no_overflow : backward_condition_segment
  (order_value_core (back_test_initial R0 word_minimum word_maximum)) R0 BackwardGT word_maximum=None.
Proof. vm_compute. reflexivity. Qed.
Example backward_unchanged_other_register :
  option_map (fun b => register_read (value_registers b) R1)
    (backward_condition_segment (order_value_core (back_test_initial R0 3 7)) R0 BackwardLT 5)=Some value_top.
Proof. vm_compute. reflexivity. Qed.
(* A branch annotation that forgets the feasible x=3,4 segment fails closure. *)
Definition back_test_program pc := if pc =? 0 then Some (OrderBase (LoopCompareImmediate R0 5)) else None.
Example backward_missing_segment_rejected : order_check back_test_program 4 (back_test_initial R0 3 7)
  [back_test_initial R0 3 7;
   OrderValue (ValueState 4 (register_write (fun _ => value_top) R0 (SignedInterval 5 5)) true)
     (Some false) (Some false)] = false.
Proof. vm_compute. reflexivity. Qed.
