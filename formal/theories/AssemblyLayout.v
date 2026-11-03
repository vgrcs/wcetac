(* SPDX-License-Identifier: BSD-3-Clause. See formal/LICENSE.
   Dense source layout and loading. The entry and image base are independent
   inputs; this first profile admits their equality, never drops a prefix.
   Metadata references and labels are checked. Unsupported commands are not
   ignored. The source interpretation below is relational, independent of
   the executable decoder and its boolean admission tests. *)
From Stdlib Require Import List String Bool ZArith Lia.
From WcetProof Require Import AssemblySyntax NumericInputWire MachineInstructions
  MachineProgram MachineRetirement.
Import ListNotations.
Local Open Scope string_scope.
Local Open Scope Z_scope.

Inductive asm_directive := AsmText | AsmAlign | AsmExport | AsmFunction.
Definition assembly_directive_names : list(string*asm_directive) :=
  [(".text",AsmText);(".align",AsmAlign);(".global",AsmExport);
   (".globl",AsmExport);(".type",AsmFunction)].
Definition assembly_decode_directive directive operands : option (list string) :=
  match directive,operands with
  | AsmText,[]=>Some []
  | AsmAlign,[AsmInteger value]=>if Z.eqb value 2 then Some [] else None
  | AsmExport,[AsmName name]=>if String.eqb name "" then None else Some [name]
  | AsmFunction,[AsmName name;AsmName kind]=>
      if negb(String.eqb name "") && String.eqb kind "%function" then Some [name] else None
  | _,_=>None end.
Inductive asm_directive_meaning : asm_directive -> list asm_operand -> list string -> Prop :=
| AsmTextMeaning : asm_directive_meaning AsmText [] []
| AsmAlignMeaning : asm_directive_meaning AsmAlign [AsmInteger 2] []
| AsmExportMeaning name : name<>"" -> asm_directive_meaning AsmExport [AsmName name] [name]
| AsmFunctionMeaning name : name<>"" ->
    asm_directive_meaning AsmFunction [AsmName name;AsmName "%function"] [name].
Inductive asm_metadata_meaning : string -> list asm_operand -> list string -> Prop :=
| AsmMetadataMeaning name operands directive references :
    In(name,directive) assembly_directive_names ->
    asm_directive_meaning directive operands references ->
    asm_metadata_meaning name operands references.
Lemma assembly_decode_directive_sound directive operands references :
  assembly_decode_directive directive operands=Some references ->
  asm_directive_meaning directive operands references.
Proof.
  destruct directive; destruct operands as [|a [|b [|c rest]]];
    cbn [assembly_decode_directive]; try discriminate; try (intro H; inversion H; constructor).
  all: destruct a; cbn [assembly_decode_directive]; try discriminate; try solve [destruct b; discriminate].
  - destruct(Z.eqb value 2)eqn:H; [|discriminate].
    apply Z.eqb_eq in H; subst; intro E; inversion E; constructor.
  - destruct(String.eqb name "")eqn:H; [discriminate|].
    intro E; inversion E; subst; constructor; now apply String.eqb_neq.
  - destruct b; cbn [assembly_decode_directive]; try discriminate.
    destruct(negb(String.eqb name "") && String.eqb name0 "%function")eqn:H; [|discriminate].
    apply andb_true_iff in H as [Hname Hkind].
    apply negb_true_iff,String.eqb_neq in Hname; apply String.eqb_eq in Hkind; subst.
    intro E; inversion E; subst; constructor; exact Hname.
Qed.

Inductive asm_command_effect := AsmEmit (instruction:machine_numeric_instruction)
  | AsmMetadata (references:list string).
Definition assembly_decode_command name operands : numeric_input_result asm_command_effect :=
  match assembly_lookup name assembly_directive_names with
  | Some directive=>match assembly_decode_directive directive operands with
    | Some references=>NumericInputDecoded(AsmMetadata references) | None=>NumericInputInvalid end
  | None=>match assembly_decode_instruction name operands with
    | NumericInputDecoded instruction=>NumericInputDecoded(AsmEmit instruction)
    | NumericInputInvalid=>NumericInputInvalid | NumericInputUnsupported=>NumericInputUnsupported end end.
Theorem assembly_decode_command_sound name operands effect :
  assembly_decode_command name operands=NumericInputDecoded effect ->
  match effect with
  | AsmEmit instruction=>asm_instruction_meaning name operands instruction
  | AsmMetadata references=>asm_metadata_meaning name operands references end.
Proof.
  unfold assembly_decode_command.
  destruct(assembly_lookup name assembly_directive_names)eqn:Hdirective.
  - destruct(assembly_decode_directive a operands)eqn:Hargs; [|discriminate].
    intro E; inversion E; subst; econstructor; eauto using assembly_lookup_sound,assembly_decode_directive_sound.
  - destruct(assembly_decode_instruction name operands)eqn:Hcode; try discriminate.
    intro E; inversion E; subst; eauto using assembly_decode_instruction_sound.
Qed.

Record assembly_layout_result := AssemblyLayoutResult {
  assembly_layout_code : list machine_numeric_instruction;
  assembly_layout_symbols : list(string*Z);
  assembly_layout_references : list string
}.
Fixpoint assembly_layout_from pc statements : numeric_input_result assembly_layout_result :=
  match statements with
  | []=>NumericInputDecoded(AssemblyLayoutResult [] [] [])
  | AsmLabel name::rest=>if String.eqb name "" then NumericInputInvalid else
    match assembly_layout_from pc rest with
    | NumericInputDecoded result=>match assembly_lookup name (assembly_layout_symbols result) with
      | Some _=>NumericInputInvalid
      | None=>NumericInputDecoded(AssemblyLayoutResult (assembly_layout_code result)
          ((name,pc)::assembly_layout_symbols result) (assembly_layout_references result)) end
    | NumericInputInvalid=>NumericInputInvalid | NumericInputUnsupported=>NumericInputUnsupported end
  | AsmCommand name operands::rest=>match assembly_decode_command name operands with
    | NumericInputDecoded(AsmEmit instruction)=>match assembly_layout_from (pc+4) rest with
      | NumericInputDecoded result=>NumericInputDecoded(AssemblyLayoutResult
        (instruction::assembly_layout_code result)(assembly_layout_symbols result)(assembly_layout_references result))
      | NumericInputInvalid=>NumericInputInvalid | NumericInputUnsupported=>NumericInputUnsupported end
    | NumericInputDecoded(AsmMetadata references)=>match assembly_layout_from pc rest with
      | NumericInputDecoded result=>NumericInputDecoded(AssemblyLayoutResult
        (assembly_layout_code result)(assembly_layout_symbols result)(references++assembly_layout_references result))
      | NumericInputInvalid=>NumericInputInvalid | NumericInputUnsupported=>NumericInputUnsupported end
    | NumericInputInvalid=>NumericInputInvalid | NumericInputUnsupported=>NumericInputUnsupported end end.

Inductive asm_layout_meaning : Z -> list asm_statement -> list machine_numeric_instruction ->
    list(string*Z) -> list string -> Prop :=
| AsmLayoutEmpty pc : asm_layout_meaning pc [] [] [] []
| AsmLayoutLabel pc name rest code symbols references :
    name<>"" -> ~In name (map fst symbols) ->
    asm_layout_meaning pc rest code symbols references ->
    asm_layout_meaning pc (AsmLabel name::rest) code ((name,pc)::symbols) references
| AsmLayoutInstruction pc name operands rest instruction code symbols references :
    asm_instruction_meaning name operands instruction ->
    asm_layout_meaning (pc+4) rest code symbols references ->
    asm_layout_meaning pc (AsmCommand name operands::rest) (instruction::code) symbols references
| AsmLayoutMetadata pc name operands rest local_references code symbols references :
    asm_metadata_meaning name operands local_references ->
    asm_layout_meaning pc rest code symbols references ->
    asm_layout_meaning pc (AsmCommand name operands::rest) code symbols (local_references++references).

Theorem assembly_layout_from_sound pc statements result :
  assembly_layout_from pc statements=NumericInputDecoded result ->
  asm_layout_meaning pc statements (assembly_layout_code result)
    (assembly_layout_symbols result)(assembly_layout_references result).
Proof.
  revert pc result; induction statements as [|[name|name operands] rest IH]; intros pc result; cbn [assembly_layout_from].
  - intro E; inversion E; constructor.
  - destruct(String.eqb name "")eqn:Hname; [discriminate|].
    destruct(assembly_layout_from pc rest)as[tail| |]eqn:Htail; try discriminate.
    destruct(assembly_lookup name (assembly_layout_symbols tail))eqn:Hfresh; [discriminate|].
    intro E; inversion E; subst; cbn; constructor.
    + now apply String.eqb_neq.
    + eapply assembly_lookup_none; exact Hfresh.
    + now apply IH.
  - destruct(assembly_decode_command name operands)as [[instruction|references]| |]eqn:Hhead; try discriminate.
    + destruct(assembly_layout_from (pc+4) rest)as[tail| |]eqn:Htail; try discriminate.
      intro E; inversion E; subst; cbn; econstructor.
      * exact(assembly_decode_command_sound _ _ _ Hhead).
      * now apply IH.
    + destruct(assembly_layout_from pc rest)as[tail| |]eqn:Htail; try discriminate.
      intro E; inversion E; subst; cbn; econstructor.
      * exact(assembly_decode_command_sound _ _ _ Hhead).
      * now apply IH.
Qed.

Lemma asm_layout_unique_symbols pc statements code symbols references :
  asm_layout_meaning pc statements code symbols references -> NoDup(map fst symbols).
Proof. intro H; induction H; cbn; constructor || assumption; assumption. Qed.

(* Label positions count emitted instructions, not source lines/directives. *)
Inductive asm_label_position (name:string) : nat -> list asm_statement -> Prop :=
| AsmLabelHere rest : asm_label_position name 0 (AsmLabel name::rest)
| AsmLabelPastLabel other index rest : asm_label_position name index rest ->
    asm_label_position name index (AsmLabel other::rest)
| AsmLabelPastInstruction mnemonic operands instruction index rest :
    asm_instruction_meaning mnemonic operands instruction -> asm_label_position name index rest ->
    asm_label_position name (S index) (AsmCommand mnemonic operands::rest)
| AsmLabelPastMetadata mnemonic operands references index rest :
    asm_metadata_meaning mnemonic operands references -> asm_label_position name index rest ->
    asm_label_position name index (AsmCommand mnemonic operands::rest).
Theorem asm_layout_symbol_addresses pc statements code symbols references :
  asm_layout_meaning pc statements code symbols references ->
  forall name address, In(name,address) symbols ->
    exists index, (index<=List.length code)%nat /\ address=pc+4*Z.of_nat index /\
      asm_label_position name index statements.
Proof.
  intro H; induction H; intros label address Hin; cbn in Hin; [contradiction| | |].
  - destruct Hin as [E|Hin].
    + inversion E; subst; exists 0%nat; split; [lia|]; split; [lia|constructor].
    + destruct(IHasm_layout_meaning _ _ Hin)as[index[Hlen[Haddress Hposition]]].
      exists index; repeat split; try assumption; now constructor.
  - destruct(IHasm_layout_meaning _ _ Hin)as[index[Hlen[Haddress Hposition]]].
    exists(S index); split; [cbn;lia|]; split; [lia|econstructor;eauto].
  - destruct(IHasm_layout_meaning _ _ Hin)as[index[Hlen[Haddress Hposition]]].
    exists index; repeat split; try assumption; econstructor;eauto.
Qed.

Inductive asm_instruction_position : nat -> list asm_statement -> machine_numeric_instruction -> Prop :=
| AsmInstructionHere name operands instruction rest : asm_instruction_meaning name operands instruction ->
    asm_instruction_position 0 (AsmCommand name operands::rest) instruction
| AsmInstructionPastLabel name index rest instruction : asm_instruction_position index rest instruction ->
    asm_instruction_position index (AsmLabel name::rest) instruction
| AsmInstructionPastInstruction name operands first index rest instruction :
    asm_instruction_meaning name operands first -> asm_instruction_position index rest instruction ->
    asm_instruction_position (S index) (AsmCommand name operands::rest) instruction
| AsmInstructionPastMetadata name operands references index rest instruction :
    asm_metadata_meaning name operands references -> asm_instruction_position index rest instruction ->
    asm_instruction_position index (AsmCommand name operands::rest) instruction.
Theorem asm_layout_instruction_subsequence pc statements code symbols references :
  asm_layout_meaning pc statements code symbols references -> forall index instruction,
    nth_error code index=Some instruction -> asm_instruction_position index statements instruction.
Proof.
  intro H; induction H; intros index target Hnth.
  - destruct index; discriminate.
  - constructor; eauto.
  - destruct index; cbn in Hnth.
    + inversion Hnth; subst; now constructor.
    + econstructor; eauto.
  - econstructor; eauto.
Qed.

Definition assembly_references_resolved (symbols:list(string*Z)) references :=
  forallb (fun name=>match assembly_lookup name symbols with Some _=>true | None=>false end) references.
Lemma assembly_references_resolved_sound symbols references :
  assembly_references_resolved symbols references=true ->
  Forall(fun name=>exists address,In(name,address)symbols)references.
Proof.
  unfold assembly_references_resolved; rewrite forallb_forall,Forall_forall.
  intros H name Hin; specialize(H name Hin).
  destruct(assembly_lookup name symbols)eqn:Hlookup; [|discriminate].
  exists z; now apply assembly_lookup_sound in Hlookup.
Qed.
Definition assembly_layout_valid base (code:list machine_numeric_instruction) :=
  (0<=?base) && (base+4*Z.of_nat(List.length code)<=?4294967291) && Z.eqb(base mod 4)0.
Definition assembly_admit_program base code : numeric_input_result machine_program :=
  if assembly_layout_valid base code then
    if machine_program_admitted(MachineProgram base code)
    then NumericInputDecoded(MachineProgram base code) else NumericInputUnsupported
  else NumericInputInvalid.
Definition assembly_load base entry_name statements : numeric_input_result machine_program :=
  match assembly_layout_from base statements with
  | NumericInputDecoded result=>
    if assembly_references_resolved(assembly_layout_symbols result)(assembly_layout_references result) then
      if String.eqb entry_name "" then
        match assembly_layout_code result with
        | []=>assembly_admit_program base [] | _=>NumericInputInvalid end
      else match assembly_lookup entry_name(assembly_layout_symbols result) with
      | None=>NumericInputInvalid
      | Some address=>if Z.eqb address base then assembly_admit_program base(assembly_layout_code result)
        else NumericInputUnsupported end
    else NumericInputInvalid
  | NumericInputInvalid=>NumericInputInvalid | NumericInputUnsupported=>NumericInputUnsupported end.
Inductive asm_entry_meaning (base:Z) : string -> list machine_numeric_instruction -> list(string*Z) -> Prop :=
| AsmEntryEmpty symbols : asm_entry_meaning base "" [] symbols
| AsmEntrySymbol name code symbols : name<>"" -> In(name,base)symbols ->
    asm_entry_meaning base name code symbols.

Lemma assembly_admit_program_sound base code program :
  assembly_admit_program base code=NumericInputDecoded program ->
  program=MachineProgram base code /\ machine_program_admitted program=true.
Proof.
  unfold assembly_admit_program.
  destruct(assembly_layout_valid base code); [|discriminate].
  destruct(machine_program_admitted(MachineProgram base code))eqn:H; [|discriminate].
  intro E; inversion E; auto.
Qed.
Theorem assembly_load_sound base entry statements program :
  assembly_load base entry statements=NumericInputDecoded program ->
  exists symbols references,
    machine_program_entry program=base /\ machine_program_admitted program=true /\
    asm_layout_meaning base statements (machine_program_code program) symbols references /\
    NoDup(map fst symbols) /\
    Forall(fun name=>exists address,In(name,address)symbols)references /\
    asm_entry_meaning base entry (machine_program_code program) symbols.
Proof.
  unfold assembly_load.
  destruct(assembly_layout_from base statements)as[result| |]eqn:Hlayout; try discriminate.
  destruct(assembly_references_resolved(assembly_layout_symbols result)(assembly_layout_references result))eqn:Hrefs; [|discriminate].
  pose proof(assembly_layout_from_sound _ _ _ Hlayout)as Hmeaning.
  pose proof(assembly_references_resolved_sound _ _ Hrefs)as Hresolved.
  destruct(String.eqb entry "")eqn:Hentry.
  - apply String.eqb_eq in Hentry; subst entry.
    destruct(assembly_layout_code result)eqn:Hcode; [|discriminate].
    intro H; apply assembly_admit_program_sound in H as [-> Hadmit].
    exists(assembly_layout_symbols result),(assembly_layout_references result).
    cbn; repeat split; try assumption; try constructor; eauto using asm_layout_unique_symbols.
  - apply String.eqb_neq in Hentry.
    destruct(assembly_lookup entry(assembly_layout_symbols result))eqn:Hlookup; [|discriminate].
    destruct(Z.eqb z base)eqn:Hbase; [|discriminate].
    apply Z.eqb_eq in Hbase; subst z.
    intro H; apply assembly_admit_program_sound in H as [-> Hadmit].
    exists(assembly_layout_symbols result),(assembly_layout_references result).
    cbn; repeat split; try assumption; eauto using asm_layout_unique_symbols.
    constructor; [assumption|eapply assembly_lookup_sound; exact Hlookup].
Qed.

Theorem assembly_load_instruction_image base entry statements program index :
  assembly_load base entry statements=NumericInputDecoded program ->
  machine_program_image program (base+4*Z.of_nat index)=
    option_map RetirementNumeric(nth_error(machine_program_code program)index).
Proof.
  intro H; apply assembly_load_sound in H as[symbols[references[Hbase _]]].
  unfold machine_program_image; rewrite Hbase; apply machine_program_image_nth.
Qed.
Theorem assembly_load_source_instruction base entry statements program index instruction :
  assembly_load base entry statements=NumericInputDecoded program ->
  nth_error(machine_program_code program)index=Some instruction ->
  asm_instruction_position index statements instruction.
Proof.
  intro H; apply assembly_load_sound in H as[symbols[references[_[_[Hmeaning _]]]]].
  now apply(asm_layout_instruction_subsequence _ _ _ _ _ Hmeaning).
Qed.

Theorem assembly_load_named_entry_at_start base entry statements program :
  entry<>"" -> assembly_load base entry statements=NumericInputDecoded program ->
  asm_label_position entry 0 statements.
Proof.
  intros Hnonempty Hload; apply assembly_load_sound in Hload as
    [symbols[references[_[_[Hmeaning[_[_ Hentry]]]]]]].
  inversion Hentry; subst; [contradiction|].
  match goal with H:In(entry,base)symbols |- _ =>
    destruct(asm_layout_symbol_addresses _ _ _ _ _ Hmeaning _ _ H)
      as[index[_[Haddress Hposition]]] end.
  assert(index=0%nat)by lia; now subst index.
Qed.

Theorem assembly_load_preserves_drained_exit base entry statements program :
  assembly_load base entry statements=NumericInputDecoded program ->
  machine_program_image program (machine_program_exit program)=None.
Proof. intro H; apply machine_program_exit_absent. Qed.

Print Assumptions assembly_load_sound.
Print Assumptions assembly_load_instruction_image.
Print Assumptions assembly_load_source_instruction.
