(* SPDX-License-Identifier: BSD-3-Clause
   Generated fixtures are untrusted; acceptance checks immutable evidence. *)
From Stdlib Require Import List String ZArith QArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineProgram
 AssemblyValues AssemblyOrderValues AssemblyPolynomial AssemblyTimingBridge AssemblyTimingCertificate
 LocalMachineProgram CollectingFinite CollectingInvariant CollectingInputWire CollectingCertificate
 CollectingFiniteCertificate CollectingCertificateTests CollectingInvariantTests.
Import ListNotations.
Open Scope Z_scope.
Definition timing_test_program := MachineProgram 0 [MachineBinary MachineAdd R0 R0 (MachineConstant 7)].
Definition timing_test_input := CollectingIndependentInput timing_test_program invariant_test_parameters invariant_test_required_registers.
Definition timing_test_row pc value := OrderValue (ValueState pc
 (register_write (fun _=> SignedInterval 0 0) R0 (SignedInterval value value)) false) None None.
Definition timing_test_counts := TimingCountEvidence [timing_test_row 0 0;timing_test_row 4 7]
 [0] [(0,PolyConstant 1);(4,PolyConstant 0)] 1.
Definition timing_test_children annotation := match collecting_annotation_successors
 timing_test_program invariant_test_parameters annotation with
 | None => [] | Some outputs => flat_map (fun output => match output with None=>[]|Some child=>[child] end) outputs end.
Fixpoint timing_test_expand fuel frontier := frontier ++ match fuel with
 | O => [] | S rest => timing_test_expand rest (flat_map timing_test_children frontier) end.
Definition timing_test_annotations := Eval vm_compute in timing_test_expand 5
 [collecting_initial_annotation timing_test_program invariant_test_wide_registers].
Definition timing_test_coverage := Eval vm_compute in map (fun a =>
 match collecting_annotation_successors timing_test_program invariant_test_parameters a with
 | None => [] | Some outputs => map (fun output => match output with
 | None => None | Some child => invariant_test_find_reference child timing_test_annotations 0 end) outputs end)
 timing_test_annotations.
Definition timing_test_certificate := Eval vm_compute in CollectingFiniteCertificate 0
 timing_test_annotations timing_test_coverage collecting_test_frozen_edges
 collecting_test_count_graph collecting_test_count_witness collecting_test_flow_graph
 collecting_test_flow_witness collecting_test_projection.
Example timing_count_valid : timing_count_check timing_test_input timing_test_counts=true.
Proof. vm_compute; reflexivity. Qed.
Example timing_joint_nonempty : assembly_timing_check timing_test_input timing_test_counts timing_test_certificate=CollectingAccepted 6.
Proof. vm_compute; reflexivity. Qed.
Definition timing_joint_nonempty_guarantee := assembly_timing_check_sound _ _ _ _ timing_joint_nonempty.
Example timing_understated_count : assembly_timing_check timing_test_input
 (TimingCountEvidence (timing_count_rows timing_test_counts) [0] (timing_count_forms timing_test_counts) 0)
 timing_test_certificate=CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example timing_missing_value_successor : timing_count_check timing_test_input
 (TimingCountEvidence [timing_test_row 0 0] [0] (timing_count_forms timing_test_counts) 1)=false.
Proof. vm_compute; reflexivity. Qed.
Example timing_wrong_initial_values : timing_count_check timing_test_input
 (TimingCountEvidence [timing_test_row 0 1;timing_test_row 4 8] [0] (timing_count_forms timing_test_counts) 1)=false.
Proof. vm_compute; reflexivity. Qed.
Example timing_program_mismatch : assembly_timing_check
 (CollectingIndependentInput (MachineProgram 0 [MachineBinary MachineSub R0 R0 (MachineConstant 7)])
 invariant_test_parameters invariant_test_required_registers) timing_test_counts timing_test_certificate=CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example timing_pc_operand_unsupported : timing_order_instruction (MachineBinary MachineAdd R0 PC (MachineConstant 1))=None.
Proof. reflexivity. Qed.
Example timing_alias_supported : timing_order_instruction (MachineBinary MachineSub SL FP (MachineConstant 1))=
 Some (AssemblyOrderSemantics.OrderBase (AssemblyValueSemantics.LoopSub SL FP 1)).
Proof. reflexivity. Qed.
Example timing_out_of_range_immediate_unsupported : timing_order_instruction
 (MachineBinary MachineAdd R0 R0 (MachineConstant 4294967296))=None.
Proof. vm_compute; reflexivity. Qed.
Example timing_count_is_retirement_not_round : timing_retired_count timing_test_program [0] 1=1.
Proof. reflexivity. Qed.
Open Scope string_scope.
Definition timing_test_model := "57435052 1 2 2 3 2 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 4 109 97 105 110".
Example timing_source_joint : assembly_timing_source_check "main:
add r0,r0,#7" timing_test_model
 timing_test_counts timing_test_certificate=CollectingAccepted 6.
Proof. vm_compute; reflexivity. Qed.
Example timing_source_branch_unsupported : assembly_timing_source_check "again:
bne again" timing_test_model
 timing_test_counts timing_test_certificate=CollectingUnknown.
Proof. vm_compute; reflexivity. Qed.
Close Scope string_scope.
Definition timing_wide_row pc lo hi := OrderValue (ValueState pc
 (register_write (fun _=> SignedInterval 0 0) R0 (SignedInterval lo hi)) false) None None.
Example timing_accepts_nonleast_values : timing_count_check timing_test_input
 (TimingCountEvidence [timing_wide_row 0 (-10) 10;timing_wide_row 4 (-3) 17]
 [0] (timing_count_forms timing_test_counts) 1)=true.
Proof. vm_compute; reflexivity. Qed.
Definition timing_two_input := CollectingIndependentInput (MachineProgram 0
 [MachineBinary MachineAdd R0 R0 (MachineConstant 1);MachineBinary MachineSub R0 R0 (MachineConstant 1)])
 invariant_test_parameters invariant_test_required_registers.
Example timing_two_retirements : timing_count_check timing_two_input
 (TimingCountEvidence [timing_test_row 0 0;timing_test_row 4 1;timing_test_row 8 0]
 [0;4] [(0,PolyConstant 2);(4,PolyConstant 1);(8,PolyConstant 0)] 2)=true.
Proof. vm_compute; reflexivity. Qed.
Definition timing_wrap_input := CollectingIndependentInput
 (MachineProgram 0 [MachineBinary MachineAdd R0 R0 (MachineConstant 1)]) invariant_test_parameters
 (SignedInterval 2147483647 2147483647 :: repeat (SignedInterval 0 0) 15).
Example timing_wrap_values : timing_count_check timing_wrap_input
 (TimingCountEvidence [timing_test_row 0 2147483647;timing_test_row 4 (-2147483648)]
 [0] (timing_count_forms timing_test_counts) 1)=true.
Proof. vm_compute; reflexivity. Qed.
