(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Menhir composition with a separately verified lexer. STOP cannot be lexed
   or consumed by a grammar production. Checking the returned buffer's STOP
   therefore proves that every source token and the explicit EOF was consumed.
   The final EOL permits a last source statement without a trailing newline. *)
From Stdlib Require Import List String Bool Arith Lia.
From WcetProof Require Import NumericInputWire AssemblySyntax AssemblyLex AssemblyParser.
Import ListNotations AssemblyParser.Gram AssemblyParser.MenhirLibParser.Inter.

Definition assembly_token lexeme := match lexeme with
| AsmLexName name => NAME name | AsmLexInteger value => INTEGER value
| AsmLexHash => HASH tt | AsmLexComma => COMMA tt | AsmLexColon => COLON tt
| AsmLexEol => EOL tt
| AsmLexLeftBracket => LBRACKET tt | AsmLexRightBracket => RBRACKET tt end.
Definition assembly_source_tokens lexemes := map assembly_token lexemes ++ [EOL tt; EOF tt].
Definition assembly_token_is_stop tok := match tok with STOP _ => true | _ => false end.
Definition assembly_tokens_without_stop word := Forall (fun tok => assembly_token_is_stop tok = false) word.
CoFixpoint assembly_end_buffer : buffer := Buf_cons (STOP tt) assembly_end_buffer.
Definition assembly_buffer_at_end input := match input with
| Buf_cons (STOP _) _ => true | _ => false end.
Definition assembly_buffer_head input := match input with Buf_cons tok _ => tok end.

Definition assembly_parse_lexemes fuel lexemes :=
  match document fuel (app_buf (assembly_source_tokens lexemes) assembly_end_buffer) with
  | Parsed_pr statements rest => if assembly_buffer_at_end rest
      then NumericInputDecoded statements else NumericInputInvalid
  | Fail_pr => NumericInputInvalid | Timeout_pr => NumericInputUnsupported end.
Definition assembly_default_parser_fuel source :=
  S (Nat.log2 (64 * S (String.length source))).
Definition assembly_parse_source_with_fuel fuel source :=
  match assembly_lex source with
  | NumericInputDecoded lexemes => assembly_parse_lexemes fuel lexemes
  | NumericInputInvalid => NumericInputInvalid | NumericInputUnsupported => NumericInputUnsupported end.
Definition assembly_parse_source source :=
  assembly_parse_source_with_fuel (assembly_default_parser_fuel source) source.

Scheme assembly_parse_tree_ind := Induction for parse_tree Sort Prop
  with assembly_parse_tree_list_ind := Induction for parse_tree_list Sort Prop.
Combined Scheme assembly_parse_trees_ind from assembly_parse_tree_ind, assembly_parse_tree_list_ind.

Lemma assembly_production_no_stop production :
  Forall (fun symbol => symbol <> T STOP't) (prod_rhs_rev production).
Proof. destruct production; repeat constructor; discriminate. Qed.

Theorem assembly_parse_tree_no_stop :
  (forall symbol word (tree : parse_tree symbol word), symbol <> T STOP't ->
    assembly_tokens_without_stop word) /\
  (forall symbols word (trees : parse_tree_list symbols word),
    Forall (fun symbol => symbol <> T STOP't) symbols -> assembly_tokens_without_stop word).
Proof.
  apply assembly_parse_trees_ind.
  - intros tok H; destruct tok; unfold assembly_tokens_without_stop; repeat constructor;
      try reflexivity; exfalso; apply H; reflexivity.
  - intros production word trees IH _; apply IH, assembly_production_no_stop.
  - intros _; constructor.
  - intros symbols left trees IHleft symbol right tree IHright Hsymbols.
    inversion Hsymbols; subst. apply Forall_app; split.
    + apply IHleft; assumption.
    + apply IHright; assumption.
Qed.

Lemma assembly_source_without_stop lexemes :
  assembly_tokens_without_stop (assembly_source_tokens lexemes).
Proof.
  unfold assembly_source_tokens,assembly_tokens_without_stop.
  apply Forall_app; split; [|repeat constructor].
  apply Forall_forall; intros tok Hin; apply in_map_iff in Hin as [lexeme [<- _]].
  destruct lexeme; reflexivity.
Qed.

(* Unlike prefix-only parser correctness, this establishes exact consumption. *)
Theorem assembly_buffer_consumed_exact source word rest :
  assembly_tokens_without_stop source -> assembly_tokens_without_stop word ->
  app_buf source assembly_end_buffer = app_buf word rest ->
  assembly_buffer_at_end rest = true -> source = word.
Proof.
  revert word rest; induction source as [|head source IH]; intros word rest Hsource Hword Heq Hend.
  - destruct word as [|first word]; [reflexivity|].
    inversion Hword; subst. cbn [app_buf] in Heq.
    pose proof (f_equal assembly_buffer_head Heq) as Hhead.
    cbn [assembly_buffer_head assembly_end_buffer] in Hhead.
    subst first; discriminate.
  - destruct word as [|first word].
    + cbn [app_buf] in Heq; subst rest. cbn [assembly_buffer_at_end] in Hend.
      inversion Hsource; subst. destruct head; discriminate.
    + inversion Hsource; subst; inversion Hword; subst.
      cbn [app_buf] in Heq; inversion Heq; subst. f_equal; eapply IH; eauto.
Qed.

Definition assembly_grammar_meaning lexemes statements : Prop :=
  exists tree : parse_tree (NT document'nt) (assembly_source_tokens lexemes),
    pt_sem tree = statements.

Theorem assembly_parse_lexemes_sound fuel lexemes statements :
  assembly_parse_lexemes fuel lexemes = NumericInputDecoded statements ->
  assembly_grammar_meaning lexemes statements.
Proof.
  unfold assembly_parse_lexemes.
  pose proof (document_correct fuel (app_buf (assembly_source_tokens lexemes) assembly_end_buffer)) as Hcorrect.
  destruct (document fuel (app_buf (assembly_source_tokens lexemes) assembly_end_buffer))
    as [| |parsed rest] eqn:Hparse; try discriminate.
  destruct (assembly_buffer_at_end rest) eqn:Hend; [|discriminate].
  intro H; inversion H; subst parsed.
  destruct Hcorrect as [word [tree [Hbuffer Hvalue]]].
  assert (Hword : assembly_tokens_without_stop word).
  { apply (proj1 assembly_parse_tree_no_stop _ _ tree); discriminate. }
  pose proof (assembly_buffer_consumed_exact _ _ _ (assembly_source_without_stop lexemes)
    Hword Hbuffer Hend) as Heq.
  subst word; exists tree; exact Hvalue.
Qed.

Theorem assembly_parse_source_checked fuel source statements :
  assembly_parse_source_with_fuel fuel source = NumericInputDecoded statements ->
  exists lexemes, assembly_lex source = NumericInputDecoded lexemes /\
    assembly_grammar_meaning lexemes statements.
Proof.
  unfold assembly_parse_source_with_fuel; destruct (assembly_lex source) as [lexemes| |] eqn:Hlex;
    try discriminate; intros H; exists lexemes; split; [reflexivity|].
  eapply assembly_parse_lexemes_sound; exact H.
Qed.

Print Assumptions assembly_buffer_consumed_exact.
Print Assumptions assembly_parse_lexemes_sound.
Print Assumptions assembly_parse_source_checked.
