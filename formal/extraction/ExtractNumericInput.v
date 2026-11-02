(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import ZArith Arith Extraction ExtrOcamlBasic ExtrOcamlNatBigInt
  ExtrOcamlZBigInt ExtrOcamlString ExtrOCamlInt63 ExtrOCamlPArray.
From WcetProof Require Import NumericInputWire.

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
(* Independent numeric program/model transport only. Decoding does not check
   a WCET certificate and exports no Accepted WCET result. This separate
   artifact leaves the existing component-checker entry points unchanged. *)
Extraction "numeric_input.ml" numeric_decode_inputs numeric_instruction_tokens.
