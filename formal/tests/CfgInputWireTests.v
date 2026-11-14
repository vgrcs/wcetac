(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List String ZArith QArith.
From WcetProof Require Import NumericInputWire CfgInputWire CfgFiniteCertificate CfgFiniteCertificateTests
 CfgInputAdmissionTests AssemblyOrderSemantics AssemblyValueSemantics LocalMachineProgram RegisterIdentity.
Import ListNotations.
Local Open Scope Z_scope.
Example cfg_input_unknown_opcode : cfg_decode_instruction [99]=NumericInputUnsupported.
Proof. reflexivity. Qed.
Example cfg_input_missing_operand : cfg_decode_instruction [0;0]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example cfg_input_bad_register : cfg_decode_instruction [2;999]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example cfg_input_trailing_operand : cfg_decode_instruction [5;8;42]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example cfg_input_invalid_priority : cfg_decode_code [(0,[99]);(4,[0;0])]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example cfg_input_unconditional : cfg_decode_instruction [6;8;0]=NumericInputDecoded (OrderBranch Always 0).
Proof. reflexivity. Qed.
Example cfg_input_alias_preserved : cfg_decode_instruction (cfg_instruction_tokens (OrderBase (LoopAdd SL R10 1)))=
 NumericInputDecoded (OrderBase (LoopAdd SL R10 1)).
Proof. apply cfg_instruction_roundtrip. Qed.
Example cfg_input_admission_roundtrip : cfg_admit_input
 (CfgRawProgram 12 (map (fun item=>(fst item,cfg_instruction_tokens (snd item))) cfg_input_up_code))
 (cfg_input_parameters cfg_up_finite_input,cfg_input_region cfg_up_finite_input)=NumericInputDecoded cfg_up_finite_input.
Proof. vm_compute; reflexivity. Qed.
Example cfg_input_negative_delay_invalid : cfg_admit_input (CfgRawProgram 4 [(0,[99])])
 (LocalMachineParameters 3 (-1),cfg_input_region cfg_up_finite_input)=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example cfg_input_pc_write_unsupported : cfg_admit_input
 (CfgRawProgram 4 [(0,cfg_instruction_tokens (OrderBase (LoopAdd PC R0 1)))])
 (cfg_input_parameters cfg_up_finite_input,cfg_input_region cfg_up_finite_input)=NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example cfg_input_program_wrong_version : cfg_decode_program "57435060 2"%string=NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example cfg_input_program_trailing : cfg_decode_program "57435060 1 0 0 42"%string=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example cfg_input_program_empty : cfg_decode_program "57435060 1 0 0"%string=NumericInputDecoded (CfgRawProgram 0 []).
Proof. vm_compute; reflexivity. Qed.
