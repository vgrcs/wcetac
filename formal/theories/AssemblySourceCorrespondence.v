(* SPDX-License-Identifier: BSD-3-Clause
   Accepted source documents correspond to their declared sequential execution.
   Reuses the existing lexer and full-input Menhir parser soundness theorems. *)
From Stdlib Require Import List String ZArith Bool Lia.
From WcetProof Require Import AssemblySyntax AssemblyLex AssemblyParse NumericInputWire
  AssemblyValueSemantics AssemblyValueSource AssemblySourceMeaning AssemblySourceDecode
  AssemblySourceLayout PotentialCount.
Import ListNotations.
Open Scope Z_scope.

Definition source_document_meaning text statements := exists lexemes,
  assembly_lexical_sequence text lexemes /\ assembly_grammar_meaning lexemes statements.

Theorem source_load_sound text code : loop_load_source text=Some code ->
  exists statements,
    assembly_parse_source text=NumericInputDecoded statements /\
    source_document_meaning text statements /\
    NoDup (map fst (source_labels 0 statements)) /\
    source_layout (source_labels 0 statements) 0 statements code.
Proof.
  unfold loop_load_source.
  destruct (assembly_parse_source text) as [statements| |] eqn:Hp; try discriminate.
  destruct (loop_source_symbols 0 statements) as [symbols|] eqn:Hs; [|discriminate].
  intro Hcode; destruct (source_symbols_sound _ _ _ Hs) as [Heq Hnd]; subst symbols.
  exists statements; split; [reflexivity|]; split.
  - destruct (assembly_parse_source_checked _ _ _ Hp) as [lexemes [Hl Hg]].
    exists lexemes; split; [now apply assembly_lex_complete_consumption|exact Hg].
  - split; [exact Hnd|now apply source_code_layout].
Qed.

Theorem source_layout_step statements code s t :
  NoDup (map fst (source_labels 0 statements)) ->
  source_layout (source_labels 0 statements) 0 statements code ->
  (source_step statements s t <-> loop_step (loop_code_image code) s t).
Proof.
  intros Hnd Hl; split.
  - intros [m [args [i [Hcmd [Hmeaning Hstep]]]]].
    assert (Hi : loop_code_image code (loop_pc s)=Some i).
    { apply (source_layout_image _ _ _ _ _ _ Hnd Hl); exists m,args; auto. }
    unfold loop_step,loop_next in *; rewrite Hi; exact Hstep.
  - intro Hstep; unfold loop_step,loop_next in Hstep.
    destruct (loop_code_image code (loop_pc s)) as [i|] eqn:Hi; [|discriminate].
    apply (source_layout_image _ _ _ _ _ _ Hnd Hl) in Hi as [m [args [Hcmd Hmeaning]]].
    exists m,args,i; repeat split; auto.
Qed.

Theorem source_layout_paths statements code s t count length increment :
  NoDup (map fst (source_labels 0 statements)) ->
  source_layout (source_labels 0 statements) 0 statements code ->
  (counted_path (source_step statements) increment s t count length <->
   counted_path (loop_step (loop_code_image code)) increment s t count length).
Proof.
  intros Hnd Hl; split; intro Hpath; induction Hpath.
  - constructor.
  - eapply CountedNext; [exact IHHpath|now apply (source_layout_step _ _ _ _ Hnd Hl)].
  - constructor.
  - eapply CountedNext; [exact IHHpath|now apply (source_layout_step _ _ _ _ Hnd Hl)].
Qed.

Theorem source_layout_deadend statements code s :
  NoDup (map fst (source_labels 0 statements)) ->
  source_layout (source_labels 0 statements) 0 statements code ->
  ((~ exists t, source_step statements s t) <-> loop_next (loop_code_image code) s=None).
Proof.
  intros Hnd Hl; split.
  - intro H; destruct (loop_next (loop_code_image code) s) as [t|] eqn:E; [|reflexivity].
    exfalso; apply H; exists t; apply (source_layout_step _ _ _ _ Hnd Hl); exact E.
  - intros Hnone [t Hstep]; apply (source_layout_step _ _ _ _ Hnd Hl) in Hstep.
    unfold loop_step in Hstep; rewrite Hnone in Hstep; discriminate.
Qed.

Theorem source_load_parsed_layout text code statements :
  loop_load_source text=Some code -> assembly_parse_source text=NumericInputDecoded statements ->
  source_document_meaning text statements /\ NoDup (map fst (source_labels 0 statements)) /\
  source_layout (source_labels 0 statements) 0 statements code.
Proof.
  intros Hload Hp; destruct (source_load_sound _ _ Hload) as [parsed [Hparsed Hrest]].
  rewrite Hp in Hparsed; inversion Hparsed; subst; exact Hrest.
Qed.
