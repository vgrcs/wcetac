(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import ZArith Extraction ExtrOcamlBasic ExtrOcamlNatBigInt
  ExtrOcamlZBigInt ExtrOcamlString ExtrOCamlInt63 ExtrOCamlPArray.
From WcetProof Require Import AssemblyPolynomialSource AssemblyPolynomialPotential AssemblyPolynomialTermination AssemblyPolynomial AssemblyPolynomialRewrite AssemblyAffinePotential AssemblyPolynomialIdentity AssemblyPolynomialReflected AssemblyPolynomialReflectedSource AssemblyPolynomialIndexed AssemblyPolynomialDense.
Extraction Language OCaml.
Extract Constant PrimArray.array "'a" => "'a Parray.t".
Extraction NoInline PrimArray.array.
Extract Constant Z.of_nat => "(fun n -> n)".
Extract Constant Z.to_nat => "(fun z -> Big_int_Z.max_big_int Big_int_Z.zero_big_int z)".
Extract Constant Nat.leb => "Big_int_Z.le_big_int".
Extract Constant Nat.ltb => "Big_int_Z.lt_big_int".
Extraction "assembly_polynomial.ml" polynomial_source_total_check polynomial_source_count_check polynomial_potential_check polynomial_substitute polynomial_rewrite_check rewrite_polynomial affine_nonwrap polynomial_identity_check reflected_source_count_check reflected_source_total_check polynomial_preexpression polynomial_indexed_source polynomial_dense_source.
