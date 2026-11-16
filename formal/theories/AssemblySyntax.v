(* SPDX-License-Identifier: BSD-3-Clause. See formal/LICENSE.
   Source AST and independently stated instruction interpretation for the
   restricted dense numeric assembly profile. Parsing is a separate layer. *)
From Stdlib Require Import List String Bool ZArith Lia.
From WcetProof Require Import RegisterIdentity WordShifts MachineInstructions NumericInputWire.
Import ListNotations.
Local Open Scope string_scope.
Local Open Scope Z_scope.

Inductive asm_operand := AsmName (name:string) | AsmInteger (value:Z) | AsmImmediate (value:Z)
  | AsmShift (kind:string) (amount:asm_operand)
  | AsmAddress (base:string) (offset:Z).
Inductive asm_statement := AsmLabel (name:string) | AsmCommand (mnemonic:string) (operands:list asm_operand).

Definition assembly_register_names : list (string * register_name) :=
  [("r0",R0);("r1",R1);("r2",R2);("r3",R3);("r4",R4);("r5",R5);
   ("r6",R6);("r7",R7);("r8",R8);("r9",R9);("r10",R10);("r11",R11);
   ("r12",R12);("r13",R13);("r14",R14);("r15",R15);
   ("sl",SL);("fp",FP);("ip",IP);("sp",SP);("lr",LR);("pc",PC)].
Fixpoint assembly_lookup {A} (name:string) (table:list(string*A)) : option A :=
  match table with []=>None | (key,value)::rest=>
    if String.eqb name key then Some value else assembly_lookup name rest end.
Lemma assembly_lookup_sound A name (table:list(string*A)) value :
  assembly_lookup name table=Some value -> In (name,value) table.
Proof.
  induction table as [|[key v] rest IH]; cbn; [discriminate|].
  destruct (String.eqb name key) eqn:H; intro E.
  - apply String.eqb_eq in H; inversion E; subst; now left.
  - right; now apply IH.
Qed.
Lemma assembly_lookup_none A name (table:list(string*A)) :
  assembly_lookup name table=None -> ~ In name (map fst table).
Proof.
  induction table as [|[key value] rest IH]; cbn; [tauto|].
  destruct (String.eqb name key) eqn:H; [discriminate|].
  intro E; apply String.eqb_neq in H; specialize (IH E); intuition congruence.
Qed.

Inductive asm_opcode :=
| AsmBinary (operation:machine_binary) | AsmMove | AsmComplement | AsmMultiplyLong.
Definition assembly_opcode_names : list(string*asm_opcode) :=
  [("add",AsmBinary MachineAdd);("sub",AsmBinary MachineSub);
   ("rsb",AsmBinary MachineRsb);("mul",AsmBinary MachineMul);
   ("and",AsmBinary MachineAnd);("orr",AsmBinary MachineOr);
   ("eor",AsmBinary MachineXor);("bic",AsmBinary MachineBic);
   ("mov",AsmMove);("mvn",AsmComplement);("smull",AsmMultiplyLong)].
Definition assembly_shift_names : list(string*shift_operation) :=
  [("lsl",ShiftLSL);("asl",ShiftLSL);("lsr",ShiftLSR);("asr",ShiftASR)].
Definition assembly_register operand := match operand with
| AsmName name=>assembly_lookup name assembly_register_names | _=>None end.
Definition assembly_word_literalb value := (-2147483648 <=? value) && (value <=? 4294967295).
Definition assembly_word operand := match operand with
| AsmName name=>option_map MachineRegister (assembly_lookup name assembly_register_names)
| AsmImmediate value=>if assembly_word_literalb value then Some(MachineConstant value) else None
| _=>None end.
Definition assembly_shift name := assembly_lookup name assembly_shift_names.

Inductive asm_register_meaning : asm_operand -> register_name -> Prop :=
| AsmRegisterMeaning name register : In (name,register) assembly_register_names ->
    asm_register_meaning (AsmName name) register.
Inductive asm_word_meaning : asm_operand -> machine_word_operand -> Prop :=
| AsmWordRegister operand register : asm_register_meaning operand register ->
    asm_word_meaning operand (MachineRegister register)
| AsmWordImmediate value : -2147483648 <= value <= 4294967295 ->
    asm_word_meaning (AsmImmediate value) (MachineConstant value).
Inductive asm_shift_meaning : string -> shift_operation -> Prop :=
| AsmShiftMeaning name operation : In (name,operation) assembly_shift_names ->
    asm_shift_meaning name operation.
Lemma assembly_register_sound operand register : assembly_register operand=Some register ->
  asm_register_meaning operand register.
Proof. destruct operand; cbn [assembly_register assembly_shift]; try discriminate; intro H; constructor; eapply assembly_lookup_sound; exact H. Qed.
Lemma assembly_word_sound operand word : assembly_word operand=Some word -> asm_word_meaning operand word.
Proof.
  destruct operand; cbn [assembly_word]; try discriminate.
  - destruct(assembly_lookup name assembly_register_names)eqn:H; cbn; [|discriminate].
    intro E; inversion E; subst; constructor; constructor; now apply assembly_lookup_sound in H.
  - destruct(assembly_word_literalb value)eqn:H; [|discriminate].
    intro E; inversion E; subst; constructor.
    unfold assembly_word_literalb in H; rewrite andb_true_iff,!Z.leb_le in H; exact H.
Qed.
Lemma assembly_shift_sound operand operation : assembly_shift operand=Some operation ->
  asm_shift_meaning operand operation.
Proof. intro H; constructor; eapply assembly_lookup_sound; exact H. Qed.

Definition assembly_decode_operands opcode operands : option machine_numeric_instruction :=
  match opcode, operands with
  | AsmBinary operation,[destination;lhs;rhs]=>
    match assembly_register destination,assembly_register lhs,assembly_word rhs with
    | Some rd,Some rn,Some operand=>Some(MachineBinary operation rd rn operand) | _,_,_=>None end
  | AsmMove,[destination;source]=>
    match assembly_register destination,assembly_word source with
    | Some rd,Some operand=>Some(MachineMove rd operand) | _,_=>None end
  | AsmComplement,[destination;source]=>
    match assembly_register destination,assembly_word source with
    | Some rd,Some operand=>Some(MachineComplement rd operand) | _,_=>None end
  | AsmMove,[destination;source;AsmShift shift amount]=>
    match assembly_register destination,assembly_register source,assembly_shift shift with
    | Some rd,Some rn,Some operation=>match amount with
      | AsmImmediate value=>Some(MachineImmediateShift operation rd rn value)
      | _=>match assembly_register amount with
        | Some rm=>Some(MachineRegisterShift operation rd rn rm) | None=>None end end
    | _,_,_=>None end
  | AsmMultiplyLong,[low;high;lhs;rhs]=>
    match assembly_register low,assembly_register high,assembly_register lhs,assembly_register rhs with
    | Some rl,Some rh,Some rn,Some rm=>Some(MachineMultiplyLong rl rh rn rm) | _,_,_,_=>None end
  | _,_=>None end.

Inductive asm_operands_meaning : asm_opcode -> list asm_operand -> machine_numeric_instruction -> Prop :=
| AsmBinaryMeaning operation d l r rd rn rhs :
    asm_register_meaning d rd -> asm_register_meaning l rn -> asm_word_meaning r rhs ->
    asm_operands_meaning (AsmBinary operation) [d;l;r] (MachineBinary operation rd rn rhs)
| AsmMoveMeaning d s rd source : asm_register_meaning d rd -> asm_word_meaning s source ->
    asm_operands_meaning AsmMove [d;s] (MachineMove rd source)
| AsmComplementMeaning d s rd source : asm_register_meaning d rd -> asm_word_meaning s source ->
    asm_operands_meaning AsmComplement [d;s] (MachineComplement rd source)
| AsmImmediateShiftMeaning d s op operation rd rn amount :
    asm_register_meaning d rd -> asm_register_meaning s rn -> asm_shift_meaning op operation ->
    asm_operands_meaning AsmMove [d;s;AsmShift op (AsmImmediate amount)]
      (MachineImmediateShift operation rd rn amount)
| AsmRegisterShiftMeaning d s op a operation rd rn rm :
    asm_register_meaning d rd -> asm_register_meaning s rn -> asm_shift_meaning op operation ->
    asm_register_meaning a rm ->
    asm_operands_meaning AsmMove [d;s;AsmShift op a] (MachineRegisterShift operation rd rn rm)
| AsmMultiplyLongMeaning l h a b rl rh rn rm :
    asm_register_meaning l rl -> asm_register_meaning h rh ->
    asm_register_meaning a rn -> asm_register_meaning b rm ->
    asm_operands_meaning AsmMultiplyLong [l;h;a;b] (MachineMultiplyLong rl rh rn rm).

Theorem assembly_decode_operands_sound opcode operands instruction :
  assembly_decode_operands opcode operands=Some instruction ->
  asm_operands_meaning opcode operands instruction.
Proof.
  destruct opcode; destruct operands as [|a [|b [|c [|d [|e rest]]]]];
    cbn [assembly_decode_operands]; try discriminate; try solve [destruct c; discriminate];
    try solve [repeat match goal with
    | |- context[match assembly_register ?x with _=>_ end] => destruct(assembly_register x)eqn:?
    | |- context[match assembly_word ?x with _=>_ end] => destruct(assembly_word x)eqn:?
    end; try discriminate;
    intro H; inversion H; subst; constructor; eauto using assembly_register_sound,assembly_word_sound].
  destruct c; try discriminate.
  cbn [assembly_decode_operands].
  destruct(assembly_register a)eqn:Ha; [|discriminate].
  destruct(assembly_register b)eqn:Hb; [|discriminate].
  destruct(assembly_shift kind)eqn:Hkind; [|discriminate].
  destruct c; cbn [assembly_register]; try discriminate.
  - destruct(assembly_lookup name assembly_register_names)eqn:Hname; [|discriminate].
    intro E; inversion E; subst; constructor; eauto using assembly_register_sound,assembly_shift_sound.
  - intro E; inversion E; subst; constructor; eauto using assembly_register_sound,assembly_shift_sound.
Qed.

Inductive asm_instruction_meaning : string -> list asm_operand -> machine_numeric_instruction -> Prop :=
| AsmInstructionMeaning name operands opcode instruction :
    In (name,opcode) assembly_opcode_names -> asm_operands_meaning opcode operands instruction ->
    asm_instruction_meaning name operands instruction.
Definition assembly_decode_instruction name operands : numeric_input_result machine_numeric_instruction :=
  match assembly_lookup name assembly_opcode_names with
  | None=>NumericInputUnsupported
  | Some opcode=>match assembly_decode_operands opcode operands with
    | Some instruction=>NumericInputDecoded instruction | None=>NumericInputInvalid end end.
Theorem assembly_decode_instruction_sound name operands instruction :
  assembly_decode_instruction name operands=NumericInputDecoded instruction ->
  asm_instruction_meaning name operands instruction.
Proof.
  unfold assembly_decode_instruction.
  destruct(assembly_lookup name assembly_opcode_names)eqn:Hop; [|discriminate].
  destruct(assembly_decode_operands a operands)eqn:Hargs; [|discriminate].
  intro E; inversion E; subst; econstructor; eauto using assembly_lookup_sound,assembly_decode_operands_sound.
Qed.

Print Assumptions assembly_decode_instruction_sound.
