(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List String ZArith Bool.
From WcetProof Require Import RegisterIdentity Word32 AssemblySyntax AssemblyValueSemantics
  AssemblyValues AssemblyValueAnalysis AssemblyValueAnalysisTests AssemblyValueSource
  AssemblySourceMeaning AssemblySourceDecode AssemblySourceLayout AssemblySourceCorrespondence
  AssemblyPotential AssemblyPotentialInference AssemblyPotentialTests
  AssemblyProgress AssemblyProgressInference AssemblyProgressTests AssemblySourceCount.
Import ListNotations.
Open Scope string_scope.
Open Scope Z_scope.

Definition source_count_test_text := "entry:
loop:
add r1,r1,#1
sub r0,r0,#1
cmp r0,#0
bne loop
".
Definition source_count_test_evidence := AssemblyTotalEvidence (count_test_rows 3)
  (PotentialWitness R0 [] 3) progress_test_ranks 3.
Example source_count_checked : assembly_source_count_check source_count_test_text
  (values_test_initial 3) (count_test_rows 3) [4] (PotentialWitness R0 [] 3) = true.
Proof. vm_compute. reflexivity. Qed.
Example source_total_checked : assembly_source_total_check source_count_test_text
  (values_test_initial 3) [4] source_count_test_evidence = true.
Proof. vm_compute. reflexivity. Qed.
Example source_total_inferred : option_map (fun e => witness_upper (total_count_witness e))
  (assembly_source_total_analyze 20 10 10 source_count_test_text (values_test_initial 3) [4]) = Some 3.
Proof. vm_compute. reflexivity. Qed.
Example source_forward_backward_labels :
  loop_load_source "bne done;loop:;sub r0,r0,#1;cmp r0,#0;bne loop;done:" =
  Some [(0,LoopBranchNE 16);(4,LoopSub R0 R0 1);(8,LoopCompareZero R0);(12,LoopBranchNE 4)].
Proof. vm_compute. reflexivity. Qed.
Example source_alias_decoding : loop_load_source "entry:;sub sl,sl,#1;cmp r10,#0;bne entry" =
  Some [(0,LoopSub SL SL 1);(4,LoopCompareZero R10);(8,LoopBranchNE 0)].
Proof. vm_compute. reflexivity. Qed.
Example source_empty_with_labels : loop_load_source "entry:;done:" = Some [].
Proof. vm_compute. reflexivity. Qed.
Example source_duplicate_rejected : loop_load_source "loop:;sub r0,r0,#1;loop:" = None.
Proof. vm_compute. reflexivity. Qed.
Example source_undefined_label_rejected : loop_load_source "bne absent" = None.
Proof. vm_compute. reflexivity. Qed.
Example source_bad_register_rejected : loop_load_source "sub r16,r16,#1" = None.
Proof. vm_compute. reflexivity. Qed.
Example source_pc_alias_rejected : loop_load_source "sub pc,pc,#1" = None.
Proof. vm_compute. reflexivity. Qed.
Example source_bad_compare_rejected : loop_load_source "cmp r0,r1" = None.
Proof. vm_compute. reflexivity. Qed.
Example source_large_immediate_rejected : loop_load_source "sub r0,r0,#4294967296" = None.
Proof. vm_compute. reflexivity. Qed.
Example source_extra_operand_rejected : loop_load_source "sub r0,r0,#1,r1" = None.
Proof. vm_compute. reflexivity. Qed.
Example source_trailing_garbage_rejected : loop_load_source "sub r0,r0,#1;?" = None.
Proof. vm_compute. reflexivity. Qed.
Example source_other_entry_rejected : assembly_source_total_check source_count_test_text
  (ValueState 4 (value_registers (values_test_initial 3)) false) [4] source_count_test_evidence = false.
Proof. vm_compute. reflexivity. Qed.
Example source_changed_program_rejected : assembly_source_total_check
  "loop:;add r1,r1,#1;sub r0,r0,#2;cmp r0,#0;bne loop"
  (values_test_initial 3) [4] source_count_test_evidence = false.
Proof. vm_compute. reflexivity. Qed.
Example source_renamed_labels_accepted : assembly_source_total_check
  "different:;add r1,r1,#1;sub r0,r0,#1;cmp r0,#0;bne different"
  (values_test_initial 3) [4] source_count_test_evidence = true.
Proof. vm_compute. reflexivity. Qed.
