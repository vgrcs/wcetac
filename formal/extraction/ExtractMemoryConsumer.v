From WcetProof Require Import ConsumerWork.
(* SPDX-License-Identifier: BSD-3-Clause; independent memory CFG checking kernel. *)
From Stdlib Require Import ZArith Arith Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt ExtrOcamlString ExtrOCamlInt63 ExtrOCamlPArray.
From WcetProof Require Import MemoryPipelineDiagnosticBytes CollectingBudget.
Extraction Language OCaml.
Extract Constant PrimArray.array "'a" => "'a Parray.t".
Extraction NoInline PrimArray.array.
Extract Constant Z.of_nat => "(fun n -> n)".
Extract Constant Z.to_nat => "(fun z -> Big_int_Z.max_big_int Big_int_Z.zero_big_int z)".
Extract Constant Nat.leb => "Big_int_Z.le_big_int".
Extract Constant Nat.ltb => "Big_int_Z.lt_big_int".
Extraction "memory_verified.ml" memory_diagnostic_bytes collecting_default_limits consumer_units.
