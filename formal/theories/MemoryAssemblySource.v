(* SPDX-License-Identifier: BSD-3-Clause
   Declarative and executable source meanings for the existing architectural
   memory subset. Bracket syntax adds no data-cache or shared-data semantics. *)
From Stdlib Require Import List String ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity AssemblySyntax AssemblyParse NumericInputWire
 AssemblyValueSource AssemblySourceMeaning AssemblySourceDecode AssemblySourceLayout
 AssemblySourceCorrespondence AssemblyOrderSource AssemblyOrderSourceMeaning
 AssemblyOrderSemantics AssemblyWordMemory AssemblyMemoryCFG MemoryPipelineInput.
Import ListNotations.
Local Open Scope string_scope.
Local Open Scope Z_scope.
Definition memory_source_access effect operands := match operands with
 |[value;AsmAddress base offset]=>
 match assembly_register value,assembly_register(AsmName base)with
 |Some r,Some b=>Some(MemoryCfgAccess(WordMemoryInstruction b offset(effect r)))
 |_,_=>None end
 |_=>None end.
Definition memory_source_instruction labels name operands :=
 match order_source_instruction labels name operands with
 |Some ins=>Some(MemoryCfgOrder ins)
 |None=>if String.eqb name "ldr"then memory_source_access WordLoad operands else
 if String.eqb name "str"then memory_source_access WordStore operands else None end.
Inductive memory_source_meaning labels : string -> list asm_operand -> memory_cfg_instruction -> Prop :=
| MemorySourceOrder name operands ins : order_source_meaning labels name operands ins ->
 memory_source_meaning labels name operands(MemoryCfgOrder ins)
| MemorySourceLoad value base offset rd rn :
 asm_register_meaning value rd -> asm_register_meaning(AsmName base)rn ->
 memory_source_meaning labels "ldr" [value;AsmAddress base offset]
 (MemoryCfgAccess(WordMemoryInstruction rn offset(WordLoad rd)))
| MemorySourceStore value base offset rs rn :
 asm_register_meaning value rs -> asm_register_meaning(AsmName base)rn ->
 memory_source_meaning labels "str" [value;AsmAddress base offset]
 (MemoryCfgAccess(WordMemoryInstruction rn offset(WordStore rs))).
Lemma memory_source_access_sound effect operands instruction :
 memory_source_access effect operands=Some instruction ->
 exists value base offset r b,operands=[value;AsmAddress base offset] /\
 asm_register_meaning value r /\ asm_register_meaning(AsmName base)b /\
 instruction=MemoryCfgAccess(WordMemoryInstruction b offset(effect r)).
Proof.
 destruct operands as[|value[|address[|extra rest]]];cbn [memory_source_access];try discriminate;
 try solve[destruct address;discriminate].
 destruct address;try discriminate.
 destruct(assembly_register value)as[r|]eqn:Hr;try discriminate.
 destruct(assembly_register(AsmName base))as[b|]eqn:Hb;try discriminate.
 intro H;inversion H;subst;exists value,base,offset,r,b;split;[reflexivity|];split.
 - eapply assembly_register_sound;exact Hr.
 - split;[eapply assembly_register_sound;exact Hb|reflexivity].
Qed.
Theorem memory_source_decode_sound labels name operands instruction :
 memory_source_instruction labels name operands=Some instruction ->
 memory_source_meaning labels name operands instruction.
Proof.
 unfold memory_source_instruction.
 destruct(order_source_instruction labels name operands)as[ins|]eqn:Ho.
 - intro H;inversion H;subst;constructor;eapply order_source_decode_sound;exact Ho.
 - destruct(String.eqb name "ldr")eqn:Hl.
   + apply String.eqb_eq in Hl;subst name;intro H.
     apply memory_source_access_sound in H as[value[base[offset[r[b[->[Hr[Hb ->]]]]]]]].
     constructor;assumption.
   + destruct(String.eqb name "str")eqn:Hs;try discriminate.
     apply String.eqb_eq in Hs;subst name;intro H.
     apply memory_source_access_sound in H as[value[base[offset[r[b[->[Hr[Hb ->]]]]]]]].
     constructor;assumption.
Qed.
Theorem memory_source_decode_complete labels name operands instruction :
 NoDup(map fst labels) -> memory_source_meaning labels name operands instruction ->
 memory_source_instruction labels name operands=Some instruction.
Proof.
 intros Hnd H;destruct H.
 - unfold memory_source_instruction;rewrite(order_source_decode_complete _ _ _ _ Hnd H);reflexivity.
 - unfold memory_source_instruction;cbn [order_source_instruction loop_source_instruction order_source_condition find order_condition_name String.eqb].
   unfold memory_source_access;rewrite(source_register_complete _ _ H),(source_register_complete _ _ H0);reflexivity.
 - unfold memory_source_instruction;cbn [order_source_instruction loop_source_instruction order_source_condition find order_condition_name String.eqb].
   unfold memory_source_access;rewrite(source_register_complete _ _ H),(source_register_complete _ _ H0);reflexivity.
Qed.
Fixpoint memory_source_code labels pc statements := match statements with
 |[]=>Some []
 |AsmLabel _::rest=>memory_source_code labels pc rest
 |AsmCommand name operands::rest=>
 match memory_source_instruction labels name operands,memory_source_code labels(pc+4)rest with
 |Some ins,Some code=>Some((pc,ins)::code)|_,_=>None end end.
Definition memory_source_load text := match assembly_parse_source text with
 |NumericInputDecoded statements=>match loop_source_symbols 0 statements with
 |Some labels=>memory_source_code labels 0 statements|None=>None end|_=>None end.
Inductive memory_source_layout labels : Z->list asm_statement->list(Z*memory_cfg_instruction)->Prop :=
| MemorySourceLayoutEmpty pc : memory_source_layout labels pc [] []
| MemorySourceLayoutLabel pc name rest code : memory_source_layout labels pc rest code ->
 memory_source_layout labels pc(AsmLabel name::rest)code
| MemorySourceLayoutCommand pc mnemonic operands instruction rest code : memory_source_meaning labels mnemonic operands instruction ->
 memory_source_layout labels(pc+4)rest code ->
 memory_source_layout labels pc(AsmCommand mnemonic operands::rest)((pc,instruction)::code).
Theorem memory_source_code_layout labels pc statements code :
 memory_source_code labels pc statements=Some code -> memory_source_layout labels pc statements code.
Proof.
 revert pc code;induction statements as[|[name|name operands]rest IH];intros pc code;cbn.
 - intro H;inversion H;constructor.
 - intro H;constructor;eapply IH;exact H.
 - destruct(memory_source_instruction labels name operands)as[ins|]eqn:Hi;
   destruct(memory_source_code labels(pc+4)rest)as[tail|]eqn:Ht;try discriminate.
   intro H;inversion H;subst;constructor.
   + eapply memory_source_decode_sound;exact Hi.
   + eapply IH;exact Ht.
Qed.
Theorem memory_source_layout_addresses labels pc statements code :
 memory_source_layout labels pc statements code -> map fst code=source_addresses pc statements.
Proof. intro H;induction H;cbn;congruence. Qed.
Theorem memory_source_layout_end labels pc statements code :
 memory_source_layout labels pc statements code -> source_end pc statements=pc+4*Z.of_nat(List.length code).
Proof.
 intro H;induction H;[cbn;lia|exact IHmemory_source_layout|].
 change(source_end(pc+4)rest=pc+4*Z.of_nat(S(List.length code))).
 rewrite Nat2Z.inj_succ,IHmemory_source_layout;lia.
Qed.
Theorem memory_source_load_sound text code : memory_source_load text=Some code ->
 exists statements,assembly_parse_source text=NumericInputDecoded statements /\
 source_document_meaning text statements /\ NoDup(map fst(source_labels 0 statements)) /\
 memory_source_layout(source_labels 0 statements)0 statements code.
Proof.
 unfold memory_source_load.
 destruct(assembly_parse_source text)as[statements| |]eqn:Hp;try discriminate.
 destruct(loop_source_symbols 0 statements)as[labels|]eqn:Hs;try discriminate.
 intro H;destruct(source_symbols_sound _ _ _ Hs)as[He Hnd];subst labels.
 exists statements;split;[reflexivity|];split.
 - destruct(assembly_parse_source_checked _ _ _ Hp)as[lexemes[Hl Hg]].
   exists lexemes;split;[now apply AssemblyLex.assembly_lex_complete_consumption|exact Hg].
 - split;[exact Hnd|eapply memory_source_code_layout;exact H].
Qed.

Theorem memory_source_layout_entries labels pc statements code :
  NoDup (map fst labels) -> memory_source_layout labels pc statements code ->
  forall address instruction, In (address,instruction) code <->
    exists mnemonic operands, source_command_at pc statements address mnemonic operands /\
      memory_source_meaning labels mnemonic operands instruction.
Proof.
  intros Hnd Hlayout; induction Hlayout; intros address ins.
  - split; [contradiction|intros [m [args [Hcmd _]]]; inversion Hcmd].
  - rewrite IHHlayout; split.
    + intros [m [args [Hcmd Hmeaning]]]; exists m,args; split; [now constructor|exact Hmeaning].
    + intros [m [args [Hcmd Hmeaning]]]; inversion Hcmd; subst; exists m,args; auto.
  - cbn; split.
    + intros [Heq|Hin].
      * inversion Heq; subst; exists mnemonic,operands; split; [constructor|assumption].
      * apply IHHlayout in Hin as [m [args [Hcmd Hmeaning]]].
        exists m,args; split; [now apply SourceCommandLater|exact Hmeaning].
    + intros [m [args [Hcmd Hmeaning]]]; inversion Hcmd; subst.
      * left; f_equal.
        pose proof (memory_source_decode_complete _ _ _ _ Hnd H) as Hd.
        pose proof (memory_source_decode_complete _ _ _ _ Hnd Hmeaning) as Hd'; congruence.
      * right; apply IHHlayout; eexists; eexists; split; eassumption.
Qed.

Lemma memory_source_image_lookup code address instruction :
  NoDup (map fst code) ->
  (memory_code_image code address=Some instruction <-> In (address,instruction) code).
Proof.
  rewrite memory_code_image_reference.
  induction code as [|[pc ins] rest IH]; cbn; intro Hnd.
  - split; [discriminate|contradiction].
  - inversion Hnd as [|? ? Hnot Htail]; subst.
    destruct (address =? pc) eqn:E.
    + apply Z.eqb_eq in E; subst address; split.
      * intro H; inversion H; subst; now left.
      * intros [H|H]; [inversion H; reflexivity|].
        exfalso; apply Hnot; apply in_map with (f:=@fst Z memory_cfg_instruction) in H; exact H.
    + rewrite (IH Htail); split; [now right|].
      intros [H|H]; [inversion H; subst; rewrite Z.eqb_refl in E; discriminate|exact H].
Qed.

Theorem memory_source_layout_image labels pc statements code address instruction :
  NoDup (map fst labels) -> memory_source_layout labels pc statements code ->
  (memory_code_image code address=Some instruction <->
    exists mnemonic operands, source_command_at pc statements address mnemonic operands /\
      memory_source_meaning labels mnemonic operands instruction).
Proof.
  intros Hnd Hl; rewrite memory_source_image_lookup.
  - eapply memory_source_layout_entries; eauto.
  - rewrite (memory_source_layout_addresses _ _ _ _ Hl); apply source_addresses_nodup.
Qed.

Theorem memory_source_layout_exit labels pc statements code :
  memory_source_layout labels pc statements code -> memory_code_image code (source_end pc statements)=None.
Proof.
  intro Hl; destruct (memory_code_image code (source_end pc statements)) as [i|] eqn:E; [|reflexivity].
  assert (Hnd : NoDup (map fst code)).
  { rewrite (memory_source_layout_addresses _ _ _ _ Hl); apply source_addresses_nodup. }
  apply (memory_source_image_lookup _ _ _ Hnd) in E.
  apply in_map with (f:=@fst Z memory_cfg_instruction) in E; cbn in E.
  rewrite (memory_source_layout_addresses _ _ _ _ Hl) in E.
  pose proof (source_addresses_before_end _ _ _ E); lia.
Qed.

Definition memory_source_next size instruction (state:memory_cfg_state) :=
 match instruction with
 |MemoryCfgOrder ins=>option_map(fun next=>(next,snd state))(order_next(fun _=>Some ins)(fst state))
 |MemoryCfgAccess ins=>word_memory_next size ins(fst state)(snd state) end.
Definition memory_source_step size statements state next := exists name operands instruction,
 source_command_at 0 statements(order_pc(fst state))name operands /\
 memory_source_meaning(source_labels 0 statements)name operands instruction /\
 memory_source_next size instruction state=Some next.
Theorem memory_source_layout_step statements code p state next :
 NoDup(map fst(source_labels 0 statements)) ->
 memory_source_layout(source_labels 0 statements)0 statements code ->
 memory_cfg_image p=memory_code_image code ->
 (memory_source_step(memory_cfg_size p)statements state next <-> memory_cfg_next p state=Some next).
Proof.
 intros Hnd Hl Hi;split.
 - intros[name[operands[instruction[Hcmd[Hm Hnext]]]]].
   assert(Himage:memory_code_image code(order_pc(fst state))=Some instruction).
   { apply(memory_source_layout_image _ _ _ _ _ _ Hnd Hl);exists name,operands;auto. }
   unfold memory_cfg_next;rewrite Hi,Himage;destruct instruction;exact Hnext.
 - unfold memory_cfg_next;rewrite Hi.
   destruct(memory_code_image code(order_pc(fst state)))as[instruction|]eqn:Himage;try discriminate.
   intro Hnext;apply(memory_source_layout_image _ _ _ _ _ _ Hnd Hl)in Himage as[name[operands[Hcmd Hm]]].
   exists name,operands,instruction;split;[exact Hcmd|];split;[exact Hm|].
   destruct instruction;exact Hnext.
Qed.
