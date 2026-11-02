(* SPDX-License-Identifier: BSD-3-Clause. Independent collecting LOCAL input witnesses. *)
From Stdlib Require Import List String ZArith QArith.
From WcetProof Require Import Wire NumericInputWire RegisterIdentity Word32 MachineInstructions
  MachineProgram LocalMachineProgram CollectingFinite CollectingInputWire.
Import ListNotations.
Local Open Scope string_scope.
Definition ci_program := "57435050 1 0 1 4 1 0 1 7".
Definition ci_model := "57435052 1 1 4 3 2 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10".
Definition ci_registers := repeat (SignedInterval (-10) 10) 16.
Definition ci_expected := CollectingIndependentInput
  (MachineProgram 0 [MachineMove R0 (MachineConstant 7)])
  (LocalMachineParameters 4 (3#2)) ci_registers.

Example ci_independent_inputs_decode :
  collecting_decode_inputs ci_program ci_model = NumericInputDecoded ci_expected.
Proof. vm_compute; reflexivity. Qed.
Example ci_decoded_input_admitted : collecting_input_admitted ci_expected = true.
Proof. eapply collecting_success_admitted; exact ci_independent_inputs_decode. Qed.
Example ci_fractional_delay_literal :
  local_machine_delay (collecting_input_parameters ci_expected) = (3#2).
Proof. reflexivity. Qed.
Example ci_interval_uncertainty_preserved :
  collecting_input_registers ci_expected = ci_registers.
Proof. reflexivity. Qed.
Example ci_unknown_profile :
  collecting_decode_inputs ci_program "57435052 1 99 4 3 2 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10" = NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example ci_unknown_model_version :
  collecting_decode_inputs ci_program "57435052 2 1 4 3 2 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10" = NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example ci_lr_model_magic_invalid :
  collecting_decode_inputs ci_program "57435051 1 1 4 3 2 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ci_negative_delay_invalid :
  collecting_decode_inputs ci_program "57435052 1 1 4 -3 2 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ci_zero_denominator_invalid :
  collecting_decode_inputs ci_program "57435052 1 1 4 3 0 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ci_negative_denominator_invalid :
  collecting_decode_inputs ci_program "57435052 1 1 4 3 -2 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ci_negative_capacity_invalid :
  collecting_decode_inputs ci_program "57435052 1 1 -1 3 2 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ci_reversed_interval_invalid :
  collecting_decode_inputs ci_program "57435052 1 1 4 3 2 10 -10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ci_word_interval_overflow_invalid :
  collecting_decode_inputs ci_program "57435052 1 1 4 3 2 0 2147483648 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ci_model_missing_interval_invalid :
  collecting_decode_inputs ci_program "57435052 1 1 4 3 2 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ci_model_extra_token_invalid :
  collecting_decode_inputs ci_program (ci_model ++ " 99") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ci_program_extra_token_invalid :
  collecting_decode_inputs (ci_program ++ " 99") ci_model = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ci_program_pc_destination_unsupported :
  collecting_decode_inputs "57435050 1 0 1 4 1 21 1 7" ci_model = NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example ci_unknown_instruction_unsupported :
  collecting_decode_inputs "57435050 1 0 1 1 99" ci_model = NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example ci_bad_later_frame_overrides_unsupported :
  collecting_decode_inputs "57435050 1 0 2 1 99 4 1 23 1 7" ci_model = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ci_bad_known_frame_overrides_unknown_profile :
  collecting_decode_inputs "57435050 1 0 1 4 1 23 1 7"
    "57435052 1 99 4 3 2 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ci_negative_delay_overrides_unknown_instruction :
  collecting_decode_inputs "57435050 1 0 1 1 99"
    "57435052 1 1 4 -3 2 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ci_empty_program_admitted :
  collecting_decode_inputs "57435050 1 0 0" ci_model =
    NumericInputDecoded (CollectingIndependentInput (MachineProgram 0 [])
      (LocalMachineParameters 4 (3#2)) ci_registers).
Proof. vm_compute; reflexivity. Qed.
Example ci_zero_capacity_zero_delay_admitted :
  collecting_decode_inputs ci_program "57435052 1 1 0 0 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0" =
    NumericInputDecoded (CollectingIndependentInput
      (MachineProgram 0 [MachineMove R0 (MachineConstant 7)])
      (LocalMachineParameters 0 0) (repeat (SignedInterval 0 0) 16)).
Proof. vm_compute; reflexivity. Qed.
Example ci_unreduced_fraction_retained :
  collecting_decode_inputs ci_program "57435052 1 1 4 6 4 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10 -10 10" =
    NumericInputDecoded (CollectingIndependentInput
      (MachineProgram 0 [MachineMove R0 (MachineConstant 7)])
      (LocalMachineParameters 4 (6#4)) ci_registers).
Proof. vm_compute; reflexivity. Qed.
Example ci_oversized_instruction_count_invalid :
  collecting_decode_inputs "57435050 1 0 9999999999999999999999999999999999999999999" ci_model =
    NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ci_misaligned_entry_invalid :
  collecting_decode_inputs "57435050 1 2 0" ci_model = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ci_program_noninteger_invalid :
  collecting_decode_inputs "57435050 1 0 1 4 1 0 1 7x" ci_model = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ci_model_noninteger_invalid :
  collecting_decode_inputs ci_program (ci_model ++ " x") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.

Example ci_program_serialized_tokens :
  collecting_program_tokens (collecting_input_program ci_expected) =
    [57435050;1;0;1;4;1;0;1;7]%Z.
Proof. reflexivity. Qed.
Example ci_program_body_roundtrip program rest :
  numeric_read_program (collecting_program_body_tokens program ++ rest)%list =
    Some (NumericRawProgram (machine_program_entry program)
      (map numeric_instruction_tokens (machine_program_code program)),rest).
Proof. apply collecting_program_body_parse_literal. Qed.
Example ci_model_body_roundtrip parameters registers rest :
  List.length registers = 16%nat ->
  collecting_read_model (collecting_model_body_tokens parameters registers ++ rest)%list =
    Some (CollectingRawModel 1 (local_machine_capacity parameters)
      (local_machine_delay parameters) registers,rest).
Proof. apply collecting_model_body_parse_literal. Qed.
Example ci_arbitrary_model_preserves_interval_literals input model rest :
  collecting_read_model input = Some (model,rest) ->
  List.length (collecting_raw_registers model) = 16%nat /\
  input = ([collecting_raw_profile model; Z.of_nat (collecting_raw_capacity model);
    Qnum (collecting_raw_delay model); Zpos (Qden (collecting_raw_delay model))] ++
    List.concat (map collecting_interval_tokens (collecting_raw_registers model)) ++ rest)%list.
Proof. apply collecting_model_body_preserves_literals. Qed.

