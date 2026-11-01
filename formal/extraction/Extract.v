(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import ZArith Arith Extraction ExtrOcamlBasic ExtrOcamlNatBigInt
  ExtrOcamlZBigInt ExtrOcamlString ExtrOCamlInt63 ExtrOCamlPArray.
From WcetProof Require Import Wire LRArithmetic InvariantArray LREvidence.

Extraction Language OCaml.
(* Keep a named alias: inlining Stdlib 9.0's polymorphic array directive
   repeats its type parameter in Rocq 9.1 output. *)
Extract Constant PrimArray.array "'a" => "'a Parray.t".
Extraction NoInline PrimArray.array.
(* NumericalBridge.v states these numerical correspondences.  As with the
   Stdlib BigInt directives, OCaml implementations remain explicit runtime
   assumptions; they do not establish a verified compiler theorem. *)
Extract Constant Z.of_nat => "(fun n -> n)".
Extract Constant Z.to_nat => "(fun z -> Big_int_Z.max_big_int Big_int_Z.zero_big_int z)".
Extract Constant Nat.leb => "Big_int_Z.le_big_int".
Extract Constant Nat.ltb => "Big_int_Z.lt_big_int".
(* Indices and semantic quantities retain arbitrary precision.  In particular,
   do not replace this with ExtrOcamlNatInt/ExtrOcamlZInt without a proved
   range/refinement argument.  The imported Zarith primitives are enumerated
   runtime assumptions, not an assertion that OCaml compilation is verified. *)
(* The invariant and LR entry points are reusable local checking helpers.
   Their semantic instantiations are not supplied by untrusted callbacks in
   the component CLI, and these exports alone authorize no WCET result. *)
Extraction "kernel.ml" check_component_bytes components_valid
  lr_contract_valid lr_finish lr_ceiling
  check_invariant_indexed_with_work check_lr_obligation check_lr_evidence_with_work.
