(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import ZArith Extraction ExtrOcamlBasic ExtrOcamlNatBigInt
  ExtrOcamlZBigInt ExtrOcamlString ExtrOCamlInt63 ExtrOCamlPArray.
From WcetProof Require Import RegisterIdentity AssemblyValueSource AssemblyValues AssemblyValueAnalysis AssemblyValueThresholds
  AssemblyPotential AssemblyPotentialInference AssemblyProgress AssemblyProgressInference AssemblySourceCount
  AssemblyAffineForm AssemblyAffinePotential AssemblyAffineProgress AssemblyAffineInference AssemblyAffineSource.
Extraction Language OCaml.
Extract Constant PrimArray.array "'a" => "'a Parray.t".
Extraction NoInline PrimArray.array.
Extract Constant Z.of_nat => "(fun n -> n)".
Extract Constant Z.to_nat => "(fun z -> Big_int_Z.max_big_int Big_int_Z.zero_big_int z)".
Extract Constant Nat.leb => "Big_int_Z.le_big_int".
Extract Constant Nat.ltb => "Big_int_Z.lt_big_int".
(* A separate pure checking kernel: no analysis or offset search exported. *)
Extraction "assembly_potential_checker.ml" potential_witness_check assembly_total_check
  assembly_source_count_check assembly_source_total_check
  affine_source_count_check affine_source_total_check.
(* Experimental producer entry points, independently useful for testing. *)
Extraction "assembly_potential.ml" loop_load_source loop_code_image value_analyze_thresholds value_program_thresholds value_analyze value_top
  affine_infer affine_default_budget potential_infer potential_witness_check register_key progress_infer assembly_total_check
  assembly_source_count_check assembly_source_total_check
  affine_source_count_check affine_source_total_check.
