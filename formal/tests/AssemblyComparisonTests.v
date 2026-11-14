(* SPDX-License-Identifier: BSD-3-Clause
   Nonzero equality guards, stored flags and source-constant value widening. *)
From Stdlib Require Import List String ZArith Bool.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues
  AssemblyValueAnalysis AssemblyValueThresholds AssemblyValueSource AssemblyPotential
  AssemblyAffineForm AssemblyAffinePotential AssemblyAffineProgress AssemblyAffineInference AssemblyAffineSource.
Import ListNotations.
Open Scope string_scope.
Open Scope Z_scope.
Definition comparison_initial lo hi := ValueState 0
  (register_write (fun _ => value_top) R0 (SignedInterval lo hi)) false.
Definition comparison_up := "loop:;add r0,r0,#1;cmp r0,#5;bne loop".
Definition comparison_down := "loop:;sub r0,r0,#1;cmp r0,#2;bne loop".
Definition comparison_beq := "loop:;add r0,r0,#1;cmp r0,#5;beq done;bne loop;done:".
Definition comparison_pretest := "loop:;cmp r0,#5;beq done;add r0,r0,#1;cmp r0,#5;bne loop;done:".
Definition comparison_result text lo hi sites := option_map
  (fun e => affine_witness_upper (affine_total_witness e))
  (affine_source_total_analyze 30 256 15 15 text (comparison_initial lo hi) sites).
Example comparison_up_bound : comparison_result comparison_up 0 0 [0]=Some 5.
Proof. vm_compute. reflexivity. Qed.
Example comparison_down_bound : comparison_result comparison_down 5 7 [0]=Some 5.
Proof. vm_compute. reflexivity. Qed.
Example comparison_beq_bound : comparison_result comparison_beq 0 0 [0]=Some 5.
Proof. vm_compute. reflexivity. Qed.
Example comparison_pretest_zero_iterations : comparison_result comparison_pretest 5 5 [8]=Some 0.
Proof. vm_compute. reflexivity. Qed.
Example comparison_pretest_range : comparison_result comparison_pretest 0 5 [8]=Some 5.
Proof. vm_compute. reflexivity. Qed.
Example comparison_unsigned_literal : comparison_result
  "loop:;add r0,r0,#1;cmp r0,#4294967295;bne loop" (-3) (-3) [0]=Some 2.
Proof. vm_compute. reflexivity. Qed.
Example comparison_thresholds_not_counts : value_program_thresholds
  [(0,LoopCompareImmediate R0 5);(4,LoopBranchNE 0)]=[0;4;5;6].
Proof. reflexivity. Qed.
Example comparison_decoding : loop_load_source "cmp r0,#5;beq done;done:" =
  Some [(0,LoopCompareImmediate R0 5);(4,LoopBranchEQ 8)].
Proof. vm_compute. reflexivity. Qed.
Example comparison_zero_compatibility : loop_load_source "cmp r0,#0" = Some [(0,LoopCompareZero R0)].
Proof. vm_compute. reflexivity. Qed.
Example comparison_register_operand_unsupported : loop_load_source "cmp r0,r1"=None.
Proof. vm_compute. reflexivity. Qed.
Example comparison_oversized_literal_rejected : loop_load_source "cmp r0,#4294967296"=None.
Proof. vm_compute. reflexivity. Qed.
Example comparison_beq_unresolved_rejected : loop_load_source "beq absent"=None.
Proof. vm_compute. reflexivity. Qed.
Example comparison_boundary_min : option_map (@List.length value_state)
  (value_successors (fun _ => Some (LoopCompareImmediate R0 word_minimum))
    (comparison_initial word_minimum word_maximum))=Some 2%nat.
Proof. vm_compute. reflexivity. Qed.
Example comparison_boundary_max : option_map (@List.length value_state)
  (value_successors (fun _ => Some (LoopCompareImmediate R0 word_maximum))
    (comparison_initial word_minimum word_maximum))=Some 2%nat.
Proof. vm_compute. reflexivity. Qed.
Example comparison_nonzero_three_alternatives : option_map (@List.length value_state)
  (value_successors (fun _ => Some (LoopCompareImmediate R0 5))
    (comparison_initial 4 6))=Some 3%nat.
Proof. vm_compute. reflexivity. Qed.
Example comparison_omitted_false_alternatives_rejected : value_check_row
  (fun p => if p =? 0 then Some (LoopCompareImmediate R0 5) else None) 4
  [ValueState 4 (value_registers (comparison_initial 5 5)) true]
  (comparison_initial 4 6)=false.
Proof. vm_compute. reflexivity. Qed.
Example comparison_beq_reads_stored_true_flag : loop_next (fun _ => Some (LoopBranchEQ 12))
  (LoopState 0 (fun _ => 99) true)=Some (LoopState 12 (fun _ => 99) true).
Proof. reflexivity. Qed.
Example comparison_beq_reads_stored_false_flag : loop_next (fun _ => Some (LoopBranchEQ 12))
  (LoopState 0 (fun _ => 0) false)=Some (LoopState 4 (fun _ => 0) false).
Proof. reflexivity. Qed.
Example comparison_unsigned_bits_set_zero : option_map loop_zero
  (loop_next (fun _ => Some (LoopCompareImmediate R0 4294967295))
    (LoopState 0 (fun _ => -1) false))=Some true.
Proof. vm_compute. reflexivity. Qed.
Example comparison_add_preserves_stale_flag : option_map loop_zero
  (loop_next (fun _ => Some (LoopAdd R0 R0 1)) (LoopState 0 (fun _ => 5) true))=Some true.
Proof. reflexivity. Qed.
Example comparison_threshold_widening_upper : value_widen_thresholds [0;4;5;6]
  (SignedInterval 0 0) (SignedInterval 0 1)=SignedInterval 0 4.
Proof. vm_compute. reflexivity. Qed.
Example comparison_threshold_budget_failure : affine_source_total_analyze 0 256 15 15
  comparison_up (comparison_initial 0 0) [0]=None.
Proof. vm_compute. reflexivity. Qed.
