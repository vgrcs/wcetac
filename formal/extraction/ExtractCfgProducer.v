(* SPDX-License-Identifier: BSD-3-Clause
   Separate producer helpers and consumer entry: inference is never exported to
   the checking executable. *)
From Stdlib Require Import ZArith Arith Extraction ExtrOcamlBasic ExtrOcamlNatBigInt
 ExtrOcamlZBigInt ExtrOcamlString ExtrOCamlInt63 ExtrOCamlPArray.
From WcetProof Require Import CfgDiagnosticBytes CfgDiagnostic CfgBudget CollectingBudget
 CfgLocalClosure AssemblyOrderImage AssemblyOrderInvariant CfgFiniteCertificate CfgInputWire CfgBoundWire CfgTimingCoverage CfgFlowCapacity CfgRoundCapacity
 AssemblyOrderValueInference AssemblyOrderInference AssemblyOrderSourceInference
 AssemblyAffineInference AssemblyOrderProgressInference AssemblyLocationEffects AssemblyLocationPotential.
Extraction Language OCaml.
Extract Constant PrimArray.array "'a" => "'a Parray.t".
Extraction NoInline PrimArray.array.
Extract Constant Z.of_nat => "(fun n -> n)".
Extract Constant Z.to_nat => "(fun z -> Big_int_Z.max_big_int Big_int_Z.zero_big_int z)".
Extract Constant Nat.leb => "Big_int_Z.le_big_int".
Extract Constant Nat.ltb => "Big_int_Z.lt_big_int".
Extraction "cfg_producer_kernel.ml" cfg_decode_inputs cfg_finite_problem cfg_finite_value_meaning
 cfg_annotation_included cfg_local_successors cfg_local_terminal cfg_local_timing_successors
 cfg_total_round_capacity cfg_diagnostic_finite cfg_packet_tokens cfg_program_tokens cfg_model_tokens
 order_value_analyze order_code_image order_program_thresholds order_infer order_progress_infer order_included
 location_effects location_terms location_witness_check.
Extraction "cfg_verified.ml" cfg_diagnostic_bytes collecting_default_limits.
