(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Fixture construction is untrusted. The computed closure check covers every
   collected pipeline/cache alternative and the terminal rows remain intervals. *)
From Stdlib Require Import List ZArith QArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineProgram
  Invariant LocalMachineProgram CollectingFinite CollectingInvariant CollectingProgram
  CollectingCertificate CollectingFiniteCertificate CollectingInputWire CollectingEmpty
  CollectingByteConsumer CollectingJoint CollectingInvariantTests.
Import ListNotations.

Definition joint_test_program := MachineProgram 0
  [MachineMove R0 (MachineRegister R2); MachineBinary MachineAdd R1 R0 (MachineConstant 3)].
Definition joint_test_registers := [SignedInterval 0 0; SignedInterval 0 0; SignedInterval 4 7]
  ++ repeat (SignedInterval 0 0) 13.
Definition joint_test_parameters := LocalMachineParameters 4 (3#2).
Definition joint_test_initial := collecting_initial_annotation joint_test_program joint_test_registers.
Definition joint_test_children annotation :=
  match collecting_annotation_successors joint_test_program joint_test_parameters annotation with
  | None => [] | Some outputs => flat_map (fun output => match output with
    | None => [] | Some child => [child] end) outputs end.
Fixpoint joint_test_expand fuel frontier := frontier ++ match fuel with
  | O => [] | S rest => joint_test_expand rest (flat_map joint_test_children frontier) end.
Definition joint_test_annotations := joint_test_expand 10 [joint_test_initial].
Definition joint_test_evidence : invariant_evidence collecting_annotation :=
  {| annotation_count := length joint_test_annotations;
     entry_reference := 0;
     annotation_at := nth_error joint_test_annotations;
     coverage_at := fun index => match nth_error joint_test_annotations index with
       | None => None
       | Some annotation => match collecting_annotation_successors joint_test_program
           joint_test_parameters annotation with
         | None => None
         | Some outputs => Some (map (fun output => match output with
           | None => None
           | Some child => invariant_test_find_reference child joint_test_annotations 0
           end) outputs) end end |}.
Definition joint_test_terminals := filter (fun annotation => collecting_program_terminal
  joint_test_program (collecting_finite_core_meaning (fst annotation))) joint_test_annotations.

Example joint_non_singleton_invariant_checked :
  check_invariant (collecting_invariant_operations joint_test_program joint_test_parameters
    joint_test_registers) tt joint_test_evidence = true.
Proof. vm_compute; reflexivity. Qed.

Example joint_non_singleton_terminal_rows_exist : joint_test_terminals <> [].
Proof. vm_compute; discriminate. Qed.

Example joint_non_singleton_terminal_intervals :
  forallb (fun annotation => collecting_finite_registers_leb
    (firstn 2 (collecting_finite_registers_state (fst annotation)))
    [SignedInterval 4 7; SignedInterval 7 10]) joint_test_terminals = true.
Proof. vm_compute; reflexivity. Qed.

Definition joint_empty_input := CollectingIndependentInput (MachineProgram 0 [])
  joint_test_parameters joint_test_registers.
Example joint_empty_result_needs_no_annotation_row :
  collecting_input_joint_result joint_empty_input collecting_empty_certificate 0.
Proof. apply collecting_check_input_joint_sound; reflexivity. Qed.

Print Assumptions joint_non_singleton_invariant_checked.
Print Assumptions joint_empty_result_needs_no_annotation_row.
