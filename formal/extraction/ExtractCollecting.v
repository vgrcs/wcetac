(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Separate extraction of the finite typed numeric/local-memory consumer.
   No byte decoder or public --verify promotion is implied by this artifact.
   Test fixtures are immutable values precomputed by Eval vm_compute during
   the proof build. Producer search is not a dependency of the exported check. *)
From Stdlib Require Import ZArith Arith Extraction ExtrOcamlBasic ExtrOcamlNatBigInt
  ExtrOcamlZBigInt ExtrOcamlString ExtrOCamlInt63 ExtrOCamlPArray.
From WcetProof Require Import Invariant Flow CollectingInvariant
  CollectingFiniteCertificate CollectingCertificateTests.

Extraction Language OCaml.
Extract Constant PrimArray.array "'a" => "'a Parray.t".
Extraction NoInline PrimArray.array.
(* These exact-arithmetic runtime bindings have the same explicit extraction
   boundary as the existing component kernel. Natural indices and all semantic
   integers remain arbitrary precision; no machine-int conversion is added. *)
Extract Constant Z.of_nat => "(fun n -> n)".
Extract Constant Z.to_nat => "(fun z -> Big_int_Z.max_big_int Big_int_Z.zero_big_int z)".
Extract Constant Nat.leb => "Big_int_Z.le_big_int".
Extract Constant Nat.ltb => "Big_int_Z.lt_big_int".

Extraction "collecting.ml" collecting_check_finite
  collecting_finite_certificate_meaning
  collecting_invariant_operations check_invariant_with_work check_flow
  collecting_test_finite_program collecting_test_finite_parameters collecting_test_finite_registers
  collecting_test_finite_certificate collecting_test_finite_fractional_certificate
  collecting_test_finite_undercharged_certificate.
