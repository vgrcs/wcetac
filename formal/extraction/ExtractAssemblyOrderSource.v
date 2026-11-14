(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import ZArith Extraction ExtrOcamlBasic ExtrOcamlNatBigInt
  ExtrOcamlZBigInt ExtrOcamlString ExtrOCamlInt63 ExtrOCamlPArray.
From WcetProof Require Import RegisterIdentity AssemblyValues AssemblyOrderSource AssemblyOrderSourceCount
  AssemblyOrderValueInference AssemblyOrderInference AssemblyOrderSourceInference AssemblyAffineInference
  AssemblyOrderProgressInference AssemblyOrderTermination AssemblyOrderSourceTermination
  AssemblyLocationSourceCount AssemblyLocationSourceTermination AssemblyLocationEffects AssemblyLocationPotential.
Extraction Language OCaml.
Extract Constant PrimArray.array "'a" => "'a Parray.t".
Extraction NoInline PrimArray.array.
Extract Constant Z.of_nat => "(fun n -> n)".
Extract Constant Z.to_nat => "(fun z -> Big_int_Z.max_big_int Big_int_Z.zero_big_int z)".
Extract Constant Nat.leb => "Big_int_Z.le_big_int".
Extract Constant Nat.ltb => "Big_int_Z.lt_big_int".
Extraction "assembly_order_source_checker.ml" order_source_count_check order_source_total_check
  location_source_count_check location_source_total_check.
Extraction "assembly_order_source.ml" order_load_source order_code_image order_source_exit value_top register_key
  order_value_analyze order_program_thresholds order_infer affine_default_budget order_source_count_check order_progress_infer order_source_total_check
  location_source_count_check location_source_total_check location_effects location_terms location_witness_check.
