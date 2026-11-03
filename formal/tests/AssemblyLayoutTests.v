(* SPDX-License-Identifier: BSD-3-Clause. Dense source loading regressions. *)
From Stdlib Require Import List String ZArith.
From WcetProof Require Import AssemblySyntax AssemblyLayout NumericInputWire
  RegisterIdentity MachineInstructions MachineProgram WordShifts.
Import ListNotations.
Local Open Scope string_scope.
Local Open Scope Z_scope.

Definition al_move := AsmCommand "mov" [AsmName "r0";AsmImmediate 7].
Definition al_add := AsmCommand "add" [AsmName "r1";AsmName "r0";AsmImmediate 3].
Definition al_code := [MachineMove R0 (MachineConstant 7);MachineBinary MachineAdd R1 R0 (MachineConstant 3)].
Definition al_source := [AsmCommand ".text" [];AsmCommand ".align" [AsmInteger 2];
  AsmCommand ".global" [AsmName "main"];
  AsmCommand ".type" [AsmName "main";AsmName "%function"];
  AsmLabel "main";al_move;AsmLabel "second";al_add;AsmLabel "end"].

Example al_dense_source : assembly_load 4096 "main" al_source=
  NumericInputDecoded(MachineProgram 4096 al_code).
Proof. vm_compute; reflexivity. Qed.
Example al_source_metadata_no_addresses : assembly_layout_from 4096 al_source=
  NumericInputDecoded(AssemblyLayoutResult al_code
    [("main",4096);("second",4100);("end",4104)] ["main";"main"]).
Proof. vm_compute; reflexivity. Qed.
Example al_no_helper_prefix_dropping :
  assembly_load 0 "main" [AsmLabel "helper";al_move;AsmLabel "main";al_add]=NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example al_unresolved_entry : assembly_load 0 "main" [al_move]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example al_duplicate_label : assembly_load 0 "main" [AsmLabel "main";al_move;AsmLabel "main"]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example al_empty_label_invalid : assembly_load 0 "" [AsmLabel ""]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example al_empty_source : assembly_load 0 "" []=NumericInputDecoded(MachineProgram 0 []).
Proof. vm_compute; reflexivity. Qed.
Example al_empty_named_source : assembly_load 0 "main" []=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example al_empty_source_named_label : assembly_load 0 "main" [AsmLabel "main"]=NumericInputDecoded(MachineProgram 0 []).
Proof. vm_compute; reflexivity. Qed.
Example al_nonempty_source_requires_entry : assembly_load 0 "" [al_move]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example al_unresolved_export : assembly_load 0 "main" [AsmCommand ".global" [AsmName "absent"];AsmLabel "main";al_move]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example al_bad_type : assembly_load 0 "main" [AsmCommand ".type" [AsmName "main";AsmName "%object"];AsmLabel "main";al_move]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example al_bad_text_arguments : assembly_load 0 "main" [AsmCommand ".text" [AsmInteger 0];AsmLabel "main";al_move]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example al_bad_alignment : assembly_load 0 "main" [AsmCommand ".align" [AsmInteger 4];AsmLabel "main";al_move]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example al_unknown_directive : assembly_load 0 "main" [AsmCommand ".word" [AsmInteger 0];AsmLabel "main";al_move]=NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example al_size_not_ignored : assembly_load 0 "main" [AsmLabel "main";al_move;AsmCommand ".size" [AsmName "main";AsmName ".-main"]]=NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example al_branch_not_ignored : assembly_load 0 "main" [AsmLabel "main";AsmCommand "b" [AsmName "main"]]=NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example al_pc_destination : assembly_load 0 "main" [AsmLabel "main";AsmCommand "mov" [AsmName "pc";AsmName "lr"]]=NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example al_pc_source : assembly_load 0 "main" [AsmLabel "main";AsmCommand "mov" [AsmName "r0";AsmName "pc"]]=
  NumericInputDecoded(MachineProgram 0 [MachineMove R0(MachineRegister PC)]).
Proof. vm_compute; reflexivity. Qed.
Example al_missing_operand : assembly_load 0 "main" [AsmLabel "main";AsmCommand "mov" [AsmName "r0"]]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example al_register_prefix_invalid : assembly_load 0 "main" [AsmLabel "main";AsmCommand "mov" [AsmName "r0suffix";AsmImmediate 0]]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example al_bare_immediate_invalid : assembly_load 0 "main" [AsmLabel "main";AsmCommand "mov" [AsmName "r0";AsmInteger 0]]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example al_modular_unsigned_literal : assembly_load 0 "main" [AsmLabel "main";AsmCommand "mvn" [AsmName "r0";AsmImmediate 4294967295]]=
  NumericInputDecoded(MachineProgram 0 [MachineComplement R0(MachineConstant 4294967295)]).
Proof. vm_compute; reflexivity. Qed.
Example al_out_of_range_literal : assembly_load 0 "main" [AsmLabel "main";AsmCommand "mov" [AsmName "r0";AsmImmediate 4294967296]]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example al_negative_literal_limit : assembly_load 0 "main" [AsmLabel "main";AsmCommand "mov" [AsmName "r0";AsmImmediate (-2147483648)]]=
  NumericInputDecoded(MachineProgram 0 [MachineMove R0(MachineConstant (-2147483648))]).
Proof. vm_compute; reflexivity. Qed.
Example al_negative_literal_overflow : assembly_load 0 "main" [AsmLabel "main";AsmCommand "mov" [AsmName "r0";AsmImmediate (-2147483649)]]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example al_negative_base : assembly_load (-4) "main" [AsmLabel "main";al_move]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example al_unaligned_base : assembly_load 2 "main" [AsmLabel "main";al_move]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example al_pc_range_overflow : assembly_load 4294967288 "main" [AsmLabel "main";al_move]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example al_shift_operand_structure : assembly_decode_instruction "mov"
  [AsmName "r0";AsmName "r1";AsmShift "lsl" (AsmImmediate 2)]=
  NumericInputDecoded(MachineImmediateShift ShiftLSL R0 R1 2).
Proof. vm_compute; reflexivity. Qed.
Example al_register_shift : assembly_decode_instruction "mov"
  [AsmName "r0";AsmName "r1";AsmShift "asr" (AsmName "r2")]=
  NumericInputDecoded(MachineRegisterShift ShiftASR R0 R1 R2).
Proof. vm_compute; reflexivity. Qed.
Example al_flat_shift_arguments_invalid : assembly_decode_instruction "mov"
  [AsmName "r0";AsmName "r1";AsmName "lsl";AsmImmediate 2]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example al_nested_shift_invalid : assembly_decode_instruction "mov"
  [AsmName "r0";AsmName "r1";AsmShift "lsl" (AsmShift "asr" (AsmImmediate 2))]=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example al_shift_admission : assembly_load 0 "main" [AsmLabel "main";AsmCommand "mov"
  [AsmName "r0";AsmName "r1";AsmShift "lsl" (AsmImmediate 32)]]=NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example al_register_lsr_unsupported : assembly_load 0 "main" [AsmLabel "main";AsmCommand "mov"
  [AsmName "r0";AsmName "r1";AsmShift "lsr" (AsmName "r2")]]=NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example al_mul_immediate_unsupported : assembly_load 0 "main" [AsmLabel "main";AsmCommand "mul"
  [AsmName "r0";AsmName "r1";AsmImmediate 2]]=NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example al_smull_alias_overlap_unsupported : assembly_load 0 "main" [AsmLabel "main";AsmCommand "smull"
  [AsmName "r10";AsmName "sl";AsmName "r1";AsmName "r2"]]=NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example al_all_binary_inventory :
  map (fun pair=>assembly_decode_instruction(fst pair)[AsmName "r0";AsmName "r1";AsmName "r2"])
    [("add",MachineAdd);("sub",MachineSub);("rsb",MachineRsb);("mul",MachineMul);
     ("and",MachineAnd);("orr",MachineOr);("eor",MachineXor);("bic",MachineBic)]=
  map (fun operation=>NumericInputDecoded(MachineBinary operation R0 R1(MachineRegister R2)))
    [MachineAdd;MachineSub;MachineRsb;MachineMul;MachineAnd;MachineOr;MachineXor;MachineBic].
Proof. vm_compute; reflexivity. Qed.
Example al_all_register_spellings :
  map(fun pair=>assembly_register(AsmName(fst pair)))assembly_register_names=
    map(fun pair=>Some(snd pair))assembly_register_names.
Proof. vm_compute; reflexivity. Qed.
Example al_relational_source_correspondence : asm_instruction_position 1 al_source
  (MachineBinary MachineAdd R1 R0(MachineConstant 3)).
Proof. eapply assembly_load_source_instruction; [exact al_dense_source|reflexivity]. Qed.
Example al_relational_entry_at_zero : asm_label_position "main" 0 al_source.
Proof. eapply assembly_load_named_entry_at_start; [discriminate|exact al_dense_source]. Qed.

Print Assumptions al_relational_source_correspondence.
