(* SPDX-License-Identifier: BSD-3-Clause
   Normalized concrete successful-prefix coverage is proved in
   CfgCheckedInvariant; this is not a termination or WCET consumer. *)
From Stdlib Require Import ZArith Arith Extraction ExtrOcamlBasic ExtrOcamlNatBigInt
 ExtrOcamlZBigInt ExtrOcamlString ExtrOCamlInt63 ExtrOCamlPArray.
From WcetProof Require Import CfgLocalClosure CfgCollectingTests CfgCheckedInvariant CfgTimingCoverage CfgFlowBinding CfgFlowBindingTests CfgRoundCapacity CfgFlowCapacity CfgFlowCapacityTests CfgBoundComposition CfgBoundCompositionTests CfgPositiveBoundFixture CfgInputAdmissionTests CfgFiniteCertificate CfgFiniteCertificateTests CfgUnconditionalTests CfgCertificateWire CfgInputWire CfgBoundWire CfgBudget CollectingBudget CfgDiagnosticBytes CfgDiagnostic.
Extraction Language OCaml.
Extract Constant PrimArray.array "'a" => "'a Parray.t".
Extraction NoInline PrimArray.array.
Extract Constant Z.of_nat => "(fun n -> n)".
Extract Constant Z.to_nat => "(fun z -> Big_int_Z.max_big_int Big_int_Z.zero_big_int z)".
Extract Constant Nat.leb => "Big_int_Z.le_big_int".
Extract Constant Nat.ltb => "Big_int_Z.lt_big_int".
Extraction "cfg_closure.ml" cfg_local_check cfg_local_check_work cfg_local_successors
 cfg_annotation_included cfg_local_timing_successors cfg_demo cfg_stationary_demo
 cfg_flow_row_ok cfg_flow_binding_ok cfg_flow_fixture cfg_flow_fixture_delay
 cfg_flow_fixture_graph cfg_flow_fixture_dims cfg_total_round_capacity
 cfg_flow_capacities_ok cfg_capacity_graph cfg_bound_components_check cfg_empty_components cfg_local_terminal cfg_up_problem cfg_up_bound_check cfg_input_up_problem cfg_input_up_bound_check
 cfg_input_up_check_with cfg_input_up_code cfg_input_up_registers
 cfg_check_finite cfg_up_finite_input cfg_make_up_finite_certificate cfg_unconditional_demo
 cfg_certificate_tokens cfg_decode_certificate cfg_check_certificate_bytes
 cfg_program_tokens cfg_model_tokens cfg_decode_inputs cfg_check_input_bytes
 cfg_packet_tokens cfg_decode_packet cfg_check_bound_bytes
 cfg_diagnostic_bytes cfg_diagnostic_finite cfg_check_budgeted_bytes collecting_default_limits cfg_structural_size.

(* Isolate the production entry point from the development reference exports. *)
Extraction "cfg_finite_kernel.ml" cfg_check_finite cfg_check_bound_bytes cfg_check_budgeted_bytes cfg_diagnostic_bytes.
