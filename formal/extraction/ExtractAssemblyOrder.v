(* SPDX-License-Identifier: BSD-3-Clause
   Experimental typed ordering checker; no producer or source frontend. *)
From Stdlib Require Import ZArith Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt.
From WcetProof Require Import AssemblyOrderPotential AssemblyOrderInvariant AssemblyOrderValues.
Extraction Language OCaml.
Extract Constant Z.of_nat => "(fun n -> n)".
Extract Constant Z.to_nat => "(fun z -> Big_int_Z.max_big_int Big_int_Z.zero_big_int z)".
Extract Constant Nat.leb => "Big_int_Z.le_big_int".
Extract Constant Nat.ltb => "Big_int_Z.lt_big_int".
Extraction "assembly_order_checker.ml" order_potential_check order_check order_successors.
