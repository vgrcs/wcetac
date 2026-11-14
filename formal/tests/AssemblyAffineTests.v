(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List String ZArith Bool.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues
  AssemblyValueAnalysis AssemblyValueAnalysisTests AssemblyPotential AssemblyPotentialTests
  AssemblyAffineForm AssemblyAffinePotential AssemblyAffineProgress AssemblyAffineInference
  AssemblyAffineSource.
Import ListNotations.
Open Scope string_scope.
Open Scope Z_scope.
Definition affine_test_negative_source := "loop:;add r0,r0,#1;cmp r0,#0;bne loop".
Definition affine_test_negative_initial := ValueState 0
  (register_write (fun _ => value_top) R0 (SignedInterval (-3) (-1))) false.
Example affine_negative_counter : option_map (fun e => affine_witness_upper (affine_total_witness e))
  (affine_source_total_analyze 20 256 10 10 affine_test_negative_source affine_test_negative_initial [0])=Some 3.
Proof. vm_compute. reflexivity. Qed.
Example affine_two_sites : option_map affine_witness_upper
  (affine_infer 256 10 values_test_program 16 (values_test_initial 3) (count_test_rows 3) [4;12])=Some 6.
Proof. vm_compute. reflexivity. Qed.
Definition affine_test_pair_source :=
  "first:;sub r0,r0,#1;cmp r0,#0;bne first;second:;sub r1,r1,#1;cmp r1,#0;bne second".
Definition affine_test_pair_initial := ValueState 0
  (register_write (register_write (fun _ => value_top) R0 (SignedInterval 1 3))
    R1 (SignedInterval 1 2)) false.
Example affine_sequential_loops : option_map (fun e => affine_witness_upper (affine_total_witness e))
  (affine_source_total_analyze 30 256 15 15 affine_test_pair_source affine_test_pair_initial [0;12])=Some 5.
Proof. vm_compute. reflexivity. Qed.
Example affine_alias_combination : affine_normalize [(SL,2);(R10,-1);(FP,3);(R11,-2)] = [(R11,1);(R10,1)].
Proof. vm_compute. reflexivity. Qed.
Example affine_negative_bounds : affine_lower [(R0,-2)] (value_registers affine_test_negative_initial)=2 /\
  affine_upper [(R0,-2)] (value_registers affine_test_negative_initial)=6.
Proof. vm_compute. split; reflexivity. Qed.
Example affine_two_site_evidence : affine_witness_check values_test_program 16
  (values_test_initial 3) (count_test_rows 3) [4;12]
  (AffineWitness [(R0,2)] [(8,1);(12,1)] 6)=true.
Proof. vm_compute. reflexivity. Qed.
Example affine_wrong_sign_rejected : affine_witness_check values_test_program 16
  (values_test_initial 3) (count_test_rows 3) [4;12]
  (AffineWitness [(R0,-2)] [(8,1);(12,1)] 6)=false.
Proof. vm_compute. reflexivity. Qed.
Example affine_small_bound_rejected : affine_witness_check values_test_program 16
  (values_test_initial 3) (count_test_rows 3) [4;12]
  (AffineWitness [(R0,2)] [(8,1);(12,1)] 5)=false.
Proof. vm_compute. reflexivity. Qed.
Example affine_omitted_rows_rejected : affine_witness_check values_test_program 16
  (values_test_initial 3) [values_test_initial 3] [4;12]
  (AffineWitness [(R0,2)] [(8,1);(12,1)] 6)=false.
Proof. vm_compute. reflexivity. Qed.
Example affine_nonleast_rows : affine_witness_check values_test_program 16
  (values_test_initial 3) (count_test_rows 100) [4;12]
  (AffineWitness [(R0,2)] [(8,1);(12,1)] 6)=true.
Proof. vm_compute. reflexivity. Qed.
Example affine_unrestricted_checker_coefficients : affine_witness_check values_test_program 16
  (values_test_initial 3) (count_test_rows 3) [4;12]
  (AffineWitness [(R0,7)] [(8,1);(12,1)] 21)=true.
Proof. vm_compute. reflexivity. Qed.
Example affine_duplicate_terms_checked : affine_witness_check values_test_program 16
  (values_test_initial 3) (count_test_rows 3) [4;12]
  (AffineWitness [(R0,3);(R0,-1)] [(8,1);(12,1)] 6)=true.
Proof. vm_compute. reflexivity. Qed.
Example affine_pc_coefficient_rejected : affine_witness_check values_test_program 16
  (values_test_initial 3) (count_test_rows 3) [4;12]
  (AffineWitness [(PC,1);(R0,2)] [(8,1);(12,1)] 6)=false.
Proof. vm_compute. reflexivity. Qed.
Example affine_zero_candidate_budget : affine_infer 0 10 values_test_program 16
  (values_test_initial 3) (count_test_rows 3) [4;12]=None.
Proof. vm_compute. reflexivity. Qed.
Example affine_single_candidates_insufficient : affine_infer 15 10 values_test_program 16
  (values_test_initial 3) (count_test_rows 3) [4;12]=None.
Proof. vm_compute. reflexivity. Qed.
Example affine_wrap_not_integer_decrement : affine_update_bound [(R0,1)]
  (ValueState 0 (register_write (fun _ => value_top) R0 (SignedInterval word_minimum word_minimum)) false)
  R0 R0 (-1)=4294967295.
Proof. vm_compute. reflexivity. Qed.
Example affine_negative_wrap_not_integer_increment : affine_update_bound [(R0,-1)]
  (ValueState 0 (register_write (fun _ => value_top) R0 (SignedInterval word_maximum word_maximum)) false)
  R0 R0 1=4294967295.
Proof. vm_compute. reflexivity. Qed.
Example affine_no_unchecked_wrap_charge : affine_check_row
  (fun _ => Some (LoopSub R0 R0 1)) [0] [(R0,1)] [(0,2147483648);(4,2147483648)]
  (ValueState 0 (register_write (fun _ => value_top) R0 (SignedInterval word_minimum word_minimum)) false)=false.
Proof. vm_compute. reflexivity. Qed.
