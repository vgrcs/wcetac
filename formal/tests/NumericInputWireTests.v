(* SPDX-License-Identifier: BSD-3-Clause. Independent typed numeric transport witnesses. *)
From Stdlib Require Import List String ZArith QArith.
From WcetProof Require Import RegisterIdentity WordShifts MachineInstructions MachineProgram MachineRoundCore NumericInputWire.
Import ListNotations.
Local Open Scope string_scope.
Definition ni_model := "57435051 1 4 1 1 1 1 1 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0".
Definition ni_program := "57435050 1 0 1 4 1 0 1 7".
Definition ni_expected := NumericIndependentInput(MachineProgram 0 [MachineMove R0(MachineConstant 7)])
  (MachineRoundModel(fun _=>None)4 1 1 1)(repeat 0%Z 16).
Example ni_independent_streams_decode : numeric_decode_inputs ni_program ni_model=NumericInputDecoded ni_expected.
Proof. vm_compute;reflexivity. Qed.
Example ni_fresh_inputs_have_admission : numeric_input_admitted ni_expected=true.
Proof. eapply numeric_success_admitted;exact ni_independent_streams_decode. Qed.
Example ni_program_trailing_tokens_invalid : numeric_decode_inputs(ni_program++" 99")ni_model=NumericInputInvalid.
Proof. vm_compute;reflexivity. Qed.
Example ni_model_trailing_tokens_invalid : numeric_decode_inputs ni_program(ni_model++" 99")=NumericInputInvalid.
Proof. vm_compute;reflexivity. Qed.
Example ni_missing_register_invalid : numeric_decode_inputs ni_program
  "57435051 1 4 1 1 1 1 1 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0"=NumericInputInvalid.
Proof. vm_compute;reflexivity. Qed.
Example ni_zero_denominator_invalid : numeric_decode_inputs ni_program
  "57435051 1 4 1 0 1 1 1 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0"=NumericInputInvalid.
Proof. vm_compute;reflexivity. Qed.
Example ni_zero_rate_invalid : numeric_decode_inputs ni_program
  "57435051 1 4 1 1 0 1 1 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0"=NumericInputInvalid.
Proof. vm_compute;reflexivity. Qed.
Example ni_negative_latency_invalid : numeric_decode_inputs ni_program
  "57435051 1 4 -1 1 1 1 1 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0"=NumericInputInvalid.
Proof. vm_compute;reflexivity. Qed.
Example ni_unsupported_pc_destination : numeric_decode_inputs "57435050 1 0 1 4 1 21 1 7"ni_model=NumericInputUnsupported.
Proof. vm_compute;reflexivity. Qed.
Example ni_unsupported_known_numeric_form : numeric_decode_inputs "57435050 1 0 1 6 0 3 0 1 1 7"ni_model=NumericInputUnsupported.
Proof. vm_compute;reflexivity. Qed.
Example ni_unknown_opcode : numeric_decode_inputs "57435050 1 0 1 1 99"ni_model=NumericInputUnsupported.
Proof. vm_compute;reflexivity. Qed.
Example ni_unknown_version : numeric_decode_inputs "57435050 2 0 0"ni_model=NumericInputUnsupported.
Proof. vm_compute;reflexivity. Qed.
Example ni_bad_register_tag : numeric_decode_inputs "57435050 1 0 1 4 1 23 1 7"ni_model=NumericInputInvalid.
Proof. vm_compute;reflexivity. Qed.
Example ni_bad_instruction_frame : numeric_decode_inputs "57435050 1 0 1 5 1 0 1 7 99"ni_model=NumericInputInvalid.
Proof. vm_compute;reflexivity. Qed.
Example ni_oversized_container : numeric_decode_inputs "57435050 1 0 99999999999999999999999999999"ni_model=NumericInputInvalid.
Proof. vm_compute;reflexivity. Qed.
Example ni_noninteger_byte_invalid : numeric_decode_inputs "57435050 1 0 1 4 1 0 1 7x"ni_model=NumericInputInvalid.
Proof. vm_compute;reflexivity. Qed.
Example ni_alias_and_huge_literal_preserved :
  numeric_decode_instruction [1%Z;22%Z;1%Z;340282366920938463463374607431768211456%Z]=
    NumericInputDecoded(MachineMove SL(MachineConstant 340282366920938463463374607431768211456%Z)).
Proof. vm_compute;reflexivity. Qed.
Example ni_all_numeric_forms_literal_roundtrip instruction :
  numeric_decode_instruction(numeric_instruction_tokens instruction)=NumericInputDecoded instruction.
Proof. apply numeric_instruction_roundtrip. Qed.
Example ni_invalid_model_overrides_unknown_code : numeric_decode_inputs "57435050 1 0 1 1 99"
  "57435051 1 4 1 1 0 1 1 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0"=NumericInputInvalid.
Proof. vm_compute;reflexivity. Qed.
Example ni_negative_entry_invalid : numeric_decode_inputs "57435050 1 -4 0"ni_model=NumericInputInvalid.
Proof. vm_compute;reflexivity. Qed.
Example ni_misaligned_entry_invalid : numeric_decode_inputs "57435050 1 2 0"ni_model=NumericInputInvalid.
Proof. vm_compute;reflexivity. Qed.
Example ni_overflow_exit_invalid : numeric_decode_inputs "57435050 1 4294967292 0"ni_model=NumericInputInvalid.
Proof. vm_compute;reflexivity. Qed.
Example ni_later_invalid_overrides_unsupported :
  numeric_decode_inputs "57435050 1 0 2 1 99 4 1 23 1 7"ni_model=NumericInputInvalid.
Proof. vm_compute;reflexivity. Qed.
Example ni_arbitrary_success_preserves_instruction input instruction :
  numeric_decode_instruction input=NumericInputDecoded instruction -> input=numeric_instruction_tokens instruction.
Proof. apply numeric_decoded_instruction_exact. Qed.
