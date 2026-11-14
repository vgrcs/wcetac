(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues AssemblyValueAnalysis.
Import ListNotations.
Open Scope Z_scope.

Definition values_test_program p :=
  if p =? 0 then Some (LoopAdd R1 R1 1) else
  if p =? 4 then Some (LoopSub R0 R0 1) else
  if p =? 8 then Some (LoopCompareZero R0) else
  if p =? 12 then Some (LoopBranchNE 0) else None.
Definition values_test_initial upper := ValueState 0
  (register_write (fun _ => SignedInterval 0 0) R0 (SignedInterval 1 upper)) false.
Definition values_test_result upper := value_analyze 20 true values_test_program 16 (values_test_initial upper).
Definition values_test_bounds rows pc flag reg :=
  map (fun a => let b := register_read (value_registers a) reg in
    (interval_lower b, interval_upper b))
    (filter (fun a => (value_pc a =? pc) && Bool.eqb (value_zero a) flag) rows).

Example values_countdown_converges :
  match values_test_result 3 with
  | Some rows => value_check values_test_program 16 (values_test_initial 3) rows
  | None => false end = true.
Proof. vm_compute. reflexivity. Qed.
Example values_countdown_header :
  option_map (fun rows => values_test_bounds rows 0 false R0) (values_test_result 3) = Some [(1,3)].
Proof. vm_compute. reflexivity. Qed.
Example values_countdown_exit :
  option_map (fun rows => values_test_bounds rows 16 true R0) (values_test_result 3) = Some [(0,0)].
Proof. vm_compute. reflexivity. Qed.
Example values_widen_accumulator :
  option_map (fun rows => values_test_bounds rows 0 false R1) (values_test_result 3) = Some [(word_minimum,word_maximum)].
Proof. vm_compute. reflexivity. Qed.
Example values_million_same_analysis_budget :
  option_map (fun rows => values_test_bounds rows 0 false R0) (values_test_result 1000000) = Some [(1,1000000)].
Proof. vm_compute. reflexivity. Qed.
Example values_million_same_static_rows :
  option_map (@length value_state) (values_test_result 1000000) =
  option_map (@length value_state) (values_test_result 3).
Proof. vm_compute. reflexivity. Qed.
Example values_budget_exhaustion :
  value_analyze 0 true values_test_program 16 (values_test_initial 3) = None.
Proof. vm_compute. reflexivity. Qed.
Example values_missing_successors_rejected :
  value_check values_test_program 16 (values_test_initial 3) [values_test_initial 3] = false.
Proof. vm_compute. reflexivity. Qed.
Example values_wrong_exit_rejected :
  match values_test_result 3 with Some rows => value_check values_test_program 20 (values_test_initial 3) rows
  | None => true end = false.
Proof. vm_compute. reflexivity. Qed.
Example values_understated_header_rejected :
  match values_test_result 3 with
  | Some rows => value_check values_test_program 16 (values_test_initial 3)
      (map (fun a => if value_pc a =? 0 then
        ValueState 0 (register_write (value_registers a) R0 (SignedInterval 1 2)) (value_zero a) else a) rows)
  | None => true end = false.
Proof. vm_compute. reflexivity. Qed.
Example values_wrap_preserved : value_shift (SignedInterval word_maximum word_maximum) 1 =
  SignedInterval word_minimum word_minimum.
Proof. vm_compute. reflexivity. Qed.
Example values_zero_split :
  option_map (map value_zero)
    (value_successors (fun _ => Some (LoopCompareZero R0))
      (ValueState 0 (fun _ => SignedInterval (-2) 2) false)) = Some [true;false;false].
Proof. vm_compute. reflexivity. Qed.
Example values_pc_operand_unsupported :
  value_successors (fun _ => Some (LoopAdd R0 PC 1)) (values_test_initial 3) = None.
Proof. vm_compute. reflexivity. Qed.
Example values_no_stale_comparison :
  let a := ValueState 12 (fun _ => SignedInterval 1 1) true in
  option_map (map value_pc) (value_successors values_test_program a) = Some [16].
Proof. vm_compute. reflexivity. Qed.
(* Infinite BNE is allowed: invariant convergence is not termination. *)
Example values_infinite_loop_invariant :
  option_map (@length value_state)
    (value_analyze 0 true (fun _ => Some (LoopBranchNE 0)) 4 (values_test_initial 3)) = Some 1%nat.
Proof. vm_compute. reflexivity. Qed.

Definition values_alias_program p :=
  if p =? 0 then Some (LoopCompareZero R10) else
  if p =? 4 then Some (LoopAdd SL SL 1) else
  if p =? 8 then Some (LoopBranchNE 0) else None.
Example values_alias_write_keeps_stored_flag :
  let initial := ValueState 0 (fun _ => SignedInterval 0 0) false in
  option_map (fun rows => values_test_bounds rows 12 true R10)
    (value_analyze 10 true values_alias_program 12 initial) = Some [(1,1)].
Proof. vm_compute. reflexivity. Qed.

Example values_nonleast_initial_accepted :
  match values_test_result 100 with
  | Some rows => value_check values_test_program 16 (values_test_initial 3) rows
  | None => false end = true.
Proof. vm_compute. reflexivity. Qed.
