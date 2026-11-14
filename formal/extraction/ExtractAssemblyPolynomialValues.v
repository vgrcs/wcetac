(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import ZArith Extraction ExtrOcamlBasic ExtrOcamlNatBigInt
  ExtrOcamlZBigInt ExtrOcamlString ExtrOCamlInt63 ExtrOCamlPArray.
From WcetProof Require Import AssemblyOrderValueInference AssemblyOrderSource AssemblyOrderSourceCount AssemblyOrderInvariant AssemblyValues.
Extraction Language OCaml.
Extract Constant PrimArray.array "'a" => "'a Parray.t".
Extraction NoInline PrimArray.array.
Extract Constant Z.of_nat => "(fun n -> n)".
Extract Constant Z.to_nat => "(fun z -> Big_int_Z.max_big_int Big_int_Z.zero_big_int z)".
Extract Constant Nat.leb => "Big_int_Z.le_big_int".
Extract Constant Nat.ltb => "Big_int_Z.lt_big_int".
Extraction "assembly_polynomial_values.ml" order_load_source order_code_image order_source_exit
 order_program_thresholds order_value_expand order_value_same order_check value_top.
