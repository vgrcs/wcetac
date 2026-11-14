(* SPDX-License-Identifier: BSD-3-Clause
   Count checking across register assignments, using independently supplied
   value rows as well as automatic inference. No execution unrolling. *)
From Stdlib Require Import List String ZArith Bool.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics
  AssemblyValues AssemblyValueAnalysis AssemblyPotential AssemblyPotentialInference
  AssemblyProgress AssemblyProgressInference AssemblySourceCount.
Import ListNotations.
Open Scope string_scope.
Open Scope Z_scope.

Definition assignment_row pc zero lo hi := ValueState pc
  (register_write (register_write (fun _ => value_top) R1 (SignedInterval 1 3))
    R0 (SignedInterval lo hi)) zero.
Definition assignment_initial := assignment_row 0 false 10 10.
Definition assignment_source := "add r0,r1,#0;loop:;sub r0,r0,#1;cmp r0,#0;bne loop".
Definition assignment_rows := [assignment_initial; assignment_row 4 false 1 3;
  assignment_row 8 false 0 2; assignment_row 12 false 1 2;
  assignment_row 12 true 0 0; assignment_row 16 true 0 0].
Definition assignment_witness := PotentialWitness R0 [(0,-7)] 3.
Definition assignment_evidence := AssemblyTotalEvidence assignment_rows assignment_witness
  [(0,1);(4,0);(8,2);(12,1);(16,0)] 2.

Example assignment_original_exact_effect_unavailable :
  potential_update assignment_initial R0 R0 R1 0 = None.
Proof. vm_compute. reflexivity. Qed.
Example assignment_upper_change :
  potential_update_bound assignment_initial R0 R0 R1 0 = Some (-7).
Proof. vm_compute. reflexivity. Qed.
Example assignment_alias_upper_change :
  potential_update_bound (ValueState 0
    (register_write (register_write (fun _ => value_top) SL (SignedInterval 10 10))
      R1 (SignedInterval 1 3)) false) R10 SL R1 0 = Some (-7).
Proof. vm_compute. reflexivity. Qed.
Example assignment_wrapping_result :
  potential_update_bound (ValueState 0
    (register_write (register_write (fun _ => value_top) R0 (SignedInterval 0 0))
      R1 (SignedInterval word_maximum word_maximum)) false) R0 R0 R1 1 = Some word_minimum.
Proof. vm_compute. reflexivity. Qed.
Example assignment_straddling_wrap_conservative :
  potential_update_bound (ValueState 0
    (register_write (register_write (fun _ => value_top) R0 (SignedInterval 0 0))
      R1 (SignedInterval (word_maximum-1) word_maximum)) false) R0 R0 R1 1 = Some word_maximum.
Proof. vm_compute. reflexivity. Qed.
Example assignment_invalid_source_register_rejected :
  potential_update_bound assignment_initial R0 R0 PC 0 = None.
Proof. vm_compute. reflexivity. Qed.
Example assignment_self_wrap_still_rejected :
  potential_update_bound (assignment_row 0 false word_minimum word_minimum)
    R0 R0 R0 (-1) = None.
Proof. vm_compute. reflexivity. Qed.
Example assignment_source_count_checked :
  assembly_source_count_check assignment_source assignment_initial assignment_rows [4]
    assignment_witness = true.
Proof. vm_compute. reflexivity. Qed.
Example assignment_source_total_checked :
  assembly_source_total_check assignment_source assignment_initial [4] assignment_evidence = true.
Proof. vm_compute. reflexivity. Qed.
Example assignment_understated_change_rejected :
  assembly_source_count_check assignment_source assignment_initial assignment_rows [4]
    (PotentialWitness R0 [(0,-8)] 2) = false.
Proof. vm_compute. reflexivity. Qed.
Example assignment_changed_source_rejected :
  assembly_source_total_check "add r0,r2,#0;loop:;sub r0,r0,#1;cmp r0,#0;bne loop"
    assignment_initial [4] assignment_evidence = false.
Proof. vm_compute. reflexivity. Qed.
Example assignment_inferred_bound :
  option_map (fun e => witness_upper (total_count_witness e))
    (assembly_source_total_analyze 20 10 10 assignment_source assignment_initial [4]) = Some 3.
Proof. vm_compute. reflexivity. Qed.
