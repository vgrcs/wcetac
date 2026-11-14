(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List String ZArith QArith.
From WcetProof Require Import Count Flow MachineInstructions MachineProgram RegisterIdentity
 CollectingInputWire CollectingCertificate CollectingFiniteCertificate
 AssemblyTimingCertificate AssemblyTimingTests AssemblyRoundCapacity AssemblyCapacityConsumer.
Import ListNotations.
Open Scope Z_scope.
Definition capacity_test_discarded_fields := CollectingFiniteCertificate
 (collecting_finite_entry timing_test_certificate) (collecting_finite_annotations timing_test_certificate)
 (collecting_finite_coverage timing_test_certificate) (collecting_finite_edges timing_test_certificate)
 (collecting_finite_count_graph timing_test_certificate) (CountWitness [] [])
 (FlowGraph 9 0 7 (map (fun e=>FlowEdge (flow_source e) (flow_target e) (-100) (flow_cost e))
   (flow_edges (collecting_finite_flow_graph timing_test_certificate))))
 (collecting_finite_flow_witness timing_test_certificate) (collecting_finite_projection timing_test_certificate).
Example capacity_assembly_replaces_counter_rows :
 assembly_capacity_check timing_test_input timing_test_counts capacity_test_discarded_fields=CollectingAccepted 6.
Proof. vm_compute; reflexivity. Qed.
Example capacity_reconstructed_not_supplied :
 map flow_capacity (flow_edges (collecting_certificate_flow_graph
 (assembly_capacity_certificate timing_test_counts capacity_test_discarded_fields)))=repeat 5 9.
Proof. vm_compute; reflexivity. Qed.
Example capacity_missing_instruction_site :
 assembly_capacity_check timing_test_input (TimingCountEvidence (timing_count_rows timing_test_counts) []
 [(0,AssemblyPolynomial.PolyConstant 0);(4,AssemblyPolynomial.PolyConstant 0)] 0)
 capacity_test_discarded_fields=CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example capacity_selected_subset_not_enough : timing_sites_complete
 (collecting_input_program timing_two_input) [0]=false.
Proof. vm_compute; reflexivity. Qed.
Example capacity_duplicate_sites_do_not_double_count : timing_sites_complete
 (collecting_input_program timing_test_input) [0;0]=true /\
 AssemblyTimingBridge.timing_retired_count (collecting_input_program timing_test_input) [0;0] 1=1.
Proof. split; reflexivity. Qed.
Example capacity_understated_assembly_bound : assembly_capacity_check timing_test_input
 (TimingCountEvidence (timing_count_rows timing_test_counts) [0] (timing_count_forms timing_test_counts) 0)
 capacity_test_discarded_fields=CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example capacity_changed_program : assembly_capacity_check
 (CollectingIndependentInput (MachineProgram 0 [MachineBinary MachineSub R0 R0 (MachineConstant 7)])
 (collecting_input_parameters timing_test_input) (collecting_input_registers timing_test_input))
 timing_test_counts capacity_test_discarded_fields=CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Open Scope string_scope.
Example capacity_source_end_to_end : assembly_capacity_source_check "main:
add r0,r0,#7" timing_test_model timing_test_counts capacity_test_discarded_fields=CollectingAccepted 6.
Proof. vm_compute; reflexivity. Qed.
Definition capacity_source_guarantee := assembly_capacity_source_sound _ _ _ _ _ capacity_source_end_to_end.
