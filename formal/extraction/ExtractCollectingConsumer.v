(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Verified byte consumer, with exact integers/rationals and validated arrays.
   Additional exported semantic/serialization functions support a separate
   untrusted producer. No producer search is included in this extraction. *)
From Stdlib Require Import ZArith Arith Extraction ExtrOcamlBasic ExtrOcamlNatBigInt
  ExtrOcamlZBigInt ExtrOcamlString ExtrOCamlInt63 ExtrOCamlPArray.
From WcetProof Require Import CollectingByteConsumer CollectingCertificateWire
  CollectingInputWire CollectingIndexed CollectingBudget CollectingEmpty
  CollectingProgram CollectingInvariant LocalRoundTiming LocalMachineProgram Wire.

Extraction Language OCaml.
Extract Constant PrimArray.array "'a" => "'a Parray.t".
Extraction NoInline PrimArray.array.
Extract Constant Z.of_nat => "(fun n -> n)".
Extract Constant Z.to_nat => "(fun z -> Big_int_Z.max_big_int Big_int_Z.zero_big_int z)".
Extract Constant Nat.leb => "Big_int_Z.le_big_int".
Extract Constant Nat.ltb => "Big_int_Z.lt_big_int".

Extraction "collecting_consumer.ml"
  collecting_check_bytes_with_work collecting_check_bytes collecting_default_limits
  collecting_decode_inputs collecting_initial_annotation collecting_program_prepare
  collecting_annotation_meaning collecting_annotation_reify collecting_program_terminal
  local_machine_bridge_parameters local_round_charge collecting_empty_certificate
  collecting_check_indexed collecting_check_empty
  collecting_certificate_tokens collecting_program_tokens collecting_model_tokens
  wire_words wire_integers collecting_structural_work collecting_indexed_visit_limit.
