(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List String Ascii ZArith QArith.
From WcetProof Require Import Wire NumericInputWire Word32 LocalMachineProgram
  AssemblyLex AssemblyModel.
Import ListNotations.
Local Open Scope string_scope.

Definition am_register_words :=
  "0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0".
Definition am_document header tail := header ++ " " ++ am_register_words ++ " " ++ tail.
Definition am_good_bytes := am_document "57435052 1 2 4 3 2" "4096 4 109 97 105 110".
Definition am_good_model := AssemblyModelInput (LocalMachineParameters 4 (3#2))
  (repeat (SignedInterval 0 0) 16) 4096 "main".

Example am_good_decodes : assembly_decode_model am_good_bytes = NumericInputDecoded am_good_model.
Proof. vm_compute; reflexivity. Qed.
Example am_exact_fraction : local_machine_delay (assembly_model_parameters am_good_model) = (3#2).
Proof. reflexivity. Qed.
Example am_base_entry_distinct : assembly_model_base am_good_model = 4096%Z /\
  assembly_model_entry am_good_model = "main".
Proof. split; reflexivity. Qed.
Example am_profile1_unsupported :
  assembly_decode_model (am_document "57435052 1 1 4 3 2" "4096 0") = NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example am_unknown_profile_unsupported : assembly_decode_model "57435052 1 99" = NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example am_unknown_version_unsupported : assembly_decode_model "57435052 2 2" = NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example am_wrong_magic_invalid : assembly_decode_model "57435051 1 2" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_empty_document_invalid : assembly_decode_model "" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_missing_body_invalid : assembly_decode_model "57435052 1 2" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_extra_integer_invalid : assembly_decode_model (am_good_bytes ++ " 0") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_extra_nonnumeric_invalid : assembly_decode_model (am_good_bytes ++ " garbage") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_negative_capacity_invalid :
  assembly_decode_model (am_document "57435052 1 2 -1 3 2" "4096 0") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_negative_delay_invalid :
  assembly_decode_model (am_document "57435052 1 2 4 -3 2" "4096 0") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_zero_denominator_invalid :
  assembly_decode_model (am_document "57435052 1 2 4 3 0" "4096 0") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_negative_denominator_invalid :
  assembly_decode_model (am_document "57435052 1 2 4 3 -2" "4096 0") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_zero_delay_capacity_allowed :
  assembly_decode_model (am_document "57435052 1 2 0 0 1" "4096 0") =
  NumericInputDecoded (AssemblyModelInput (LocalMachineParameters 0 0)
    (repeat (SignedInterval 0 0) 16) 4096 "").
Proof. vm_compute; reflexivity. Qed.
Example am_empty_entry_allowed :
  assembly_decode_model (am_document "57435052 1 2 4 3 2" "4096 0") =
  NumericInputDecoded (AssemblyModelInput (LocalMachineParameters 4 (3#2))
    (repeat (SignedInterval 0 0) 16) 4096 "").
Proof. vm_compute; reflexivity. Qed.
Example am_negative_ascii_invalid :
  assembly_decode_model (am_document "57435052 1 2 4 3 2" "4096 1 -1") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_nonascii_invalid :
  assembly_decode_model (am_document "57435052 1 2 4 3 2" "4096 1 128") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_wrapping_ascii_invalid :
  assembly_decode_model (am_document "57435052 1 2 4 3 2" "4096 1 365") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_nul_entry_invalid :
  assembly_decode_model (am_document "57435052 1 2 4 3 2" "4096 1 0") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_space_entry_invalid :
  assembly_decode_model (am_document "57435052 1 2 4 3 2" "4096 3 97 32 98") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_trailing_comment_invalid :
  assembly_decode_model (am_document "57435052 1 2 4 3 2" "4096 2 97 64") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_leading_space_invalid :
  assembly_decode_model (am_document "57435052 1 2 4 3 2" "4096 2 32 97") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_numeric_entry_invalid :
  assembly_decode_model (am_document "57435052 1 2 4 3 2" "4096 1 49") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_missing_entry_byte_invalid :
  assembly_decode_model (am_document "57435052 1 2 4 3 2" "4096 4 109 97 105") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_negative_entry_length_invalid :
  assembly_decode_model (am_document "57435052 1 2 4 3 2" "4096 -1") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_unbounded_length_invalid :
  assembly_decode_model (am_document "57435052 1 2 4 3 2" "4096 999999999999999999999999999999") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_entry_case_preserved :
  assembly_decode_model (am_document "57435052 1 2 4 3 2" "4096 4 77 65 73 78") =
  NumericInputDecoded (AssemblyModelInput (LocalMachineParameters 4 (3#2))
    (repeat (SignedInterval 0 0) 16) 4096 "MAIN").
Proof. vm_compute; reflexivity. Qed.
Example am_negative_base_preserved_for_loader :
  assembly_decode_model (am_document "57435052 1 2 4 3 2" "-1 0") =
  NumericInputDecoded (AssemblyModelInput (LocalMachineParameters 4 (3#2))
    (repeat (SignedInterval 0 0) 16) (-1) "").
Proof. vm_compute; reflexivity. Qed.
Example am_reversed_interval_invalid :
  assembly_decode_model "57435052 1 2 4 3 2 1 -1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 4096 0" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example am_literal_serialization :
  wire_integers (wire_words am_good_bytes []) = Some (assembly_model_tokens am_good_model).
Proof. pose proof am_good_decodes as H; apply assembly_decode_model_sound in H as [H _]; exact H. Qed.
Example am_valid_roundtrip : assembly_decode_model am_good_bytes = NumericInputDecoded am_good_model.
Proof.
  apply assembly_model_valid_serialized_decode; [exact am_literal_serialization|].
  vm_compute; reflexivity.
Qed.
Example am_entry_name_is_ascii : assembly_ascii_string "main".
Proof. apply assembly_entry_admitted_ascii; vm_compute; reflexivity. Qed.
