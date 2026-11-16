(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   ASCII assembly tokenization, independent of the parser and producer.
   Identifiers retain their spelling/case; numeric literals are exact signed
   decimal integers.  Newline and semicolon are statement separators.  Only
   spaces, tabs, carriage returns and @ comments are erased.  No byte is
   silently discarded, and a decimal token cannot hide an adjacent suffix. *)
From Stdlib Require Import List String Ascii Bool Arith ZArith Lia.
From WcetProof Require Import NumericInputWire.
Import ListNotations.
Local Open Scope string_scope.

Inductive assembly_lexeme :=
| AsmLexName (name : string)
| AsmLexInteger (value : Z)
| AsmLexHash | AsmLexComma | AsmLexColon | AsmLexEol
| AsmLexLeftBracket | AsmLexRightBracket.

Definition assembly_ascii_between lo hi c :=
  (lo <=? nat_of_ascii c)%nat && (nat_of_ascii c <=? hi)%nat.
Definition assembly_digit c := assembly_ascii_between 48 57 c.
Definition assembly_name_start c :=
  assembly_ascii_between 65 90 c || assembly_ascii_between 97 122 c ||
  existsb (Ascii.eqb c) (map ascii_of_nat [95;46;37;36]).
Definition assembly_name_continue c := assembly_name_start c || assembly_digit c.
Definition assembly_space c :=
  existsb (Ascii.eqb c) (map ascii_of_nat [9;13;32]).
Definition assembly_comment_char c := negb (Ascii.eqb c (ascii_of_nat 10)).
Definition assembly_punctuation c : option assembly_lexeme :=
  if Ascii.eqb c (ascii_of_nat 91) then Some AsmLexLeftBracket else
  if Ascii.eqb c (ascii_of_nat 93) then Some AsmLexRightBracket else
  if Ascii.eqb c (ascii_of_nat 35) then Some AsmLexHash else
  if Ascii.eqb c (ascii_of_nat 44) then Some AsmLexComma else
  if Ascii.eqb c (ascii_of_nat 58) then Some AsmLexColon else
  if Ascii.eqb c (ascii_of_nat 10) || Ascii.eqb c (ascii_of_nat 59)
  then Some AsmLexEol else None.
Definition assembly_numeric_boundary input := match input with
  | EmptyString => true
  | String c _ => assembly_space c || Ascii.eqb c (ascii_of_nat 64) ||
      match assembly_punctuation c with Some _ => true | None => false end
  end.

Fixpoint assembly_span (p : ascii -> bool) input : string * string :=
  match input with
  | EmptyString => (EmptyString, EmptyString)
  | String c tail => if p c then
      let '(prefix, rest) := assembly_span p tail in (String c prefix, rest)
      else (EmptyString, input)
  end.

Inductive assembly_all (p : ascii -> bool) : string -> Prop :=
| AssemblyAllEmpty : assembly_all p EmptyString
| AssemblyAllCons c tail : p c = true -> assembly_all p tail ->
    assembly_all p (String c tail).
Definition assembly_stopped (p : ascii -> bool) rest :=
  match rest with EmptyString => True | String c _ => p c = false end.

Lemma assembly_span_spec p input prefix rest :
  assembly_span p input = (prefix, rest) ->
  input = prefix ++ rest /\ assembly_all p prefix /\ assembly_stopped p rest.
Proof.
  revert prefix rest; induction input as [|c tail IH]; intros prefix rest H.
  - cbn [assembly_span] in H; inversion H; subst; repeat split; constructor.
  - cbn [assembly_span] in H. destruct (p c) eqn:Hc.
    + destruct (assembly_span p tail) as [front suffix] eqn:Hs.
      inversion H; subst prefix rest. specialize (IH _ _ eq_refl).
      destruct IH as [He [Ha Hb]]. subst tail. repeat split; auto.
      constructor; assumption.
    + inversion H; subst prefix rest. repeat split; auto; constructor.
Qed.

Lemma assembly_append_length a b :
  String.length (a ++ b) = (String.length a + String.length b)%nat.
Proof. induction a; cbn; auto. Qed.

Lemma assembly_span_suffix_length p input prefix rest :
  assembly_span p input = (prefix, rest) ->
  (String.length rest <= String.length input)%nat.
Proof.
  intros H; apply assembly_span_spec in H; destruct H as [-> _].
  rewrite assembly_append_length; lia.
Qed.

Definition assembly_digit_value c : Z := Z.of_nat (nat_of_ascii c - 48).
Fixpoint assembly_decimal_fold digits (acc : Z) : Z :=
  match digits with
  | EmptyString => acc
  | String c tail => assembly_decimal_fold tail (10 * acc + assembly_digit_value c)%Z
  end.

Inductive assembly_decimal_value : string -> Z -> Z -> Prop :=
| AssemblyDecimalEmpty acc : assembly_decimal_value EmptyString acc acc
| AssemblyDecimalCons c tail acc value : assembly_digit c = true ->
    assembly_decimal_value tail (10 * acc + assembly_digit_value c)%Z value ->
    assembly_decimal_value (String c tail) acc value.

Lemma assembly_decimal_fold_sound digits acc :
  assembly_all assembly_digit digits ->
  assembly_decimal_value digits acc (assembly_decimal_fold digits acc).
Proof.
  intros H; revert acc; induction H; intros acc; cbn [assembly_decimal_fold];
    constructor; auto.
Qed.

Inductive assembly_decimal_literal : string -> Z -> Prop :=
| AssemblyUnsigned digits value : digits <> EmptyString ->
    assembly_decimal_value digits 0 value -> assembly_decimal_literal digits value
| AssemblyPositive digits value : digits <> EmptyString ->
    assembly_decimal_value digits 0 value ->
    assembly_decimal_literal (String (ascii_of_nat 43) digits) value
| AssemblyNegative digits value : digits <> EmptyString ->
    assembly_decimal_value digits 0 value ->
    assembly_decimal_literal (String (ascii_of_nat 45) digits) (- value)%Z.

(* This grammar describes complete consumed prefixes independently of the
   scanning function.  Maximal identifier/comment spans and the decimal
   delimiter condition are part of the lexical language. *)
Inductive assembly_lexical_unit : string -> option assembly_lexeme -> string -> Prop :=
| AssemblyUnitSpace c rest : assembly_space c = true ->
    assembly_lexical_unit (String c rest) None rest
| AssemblyUnitPunctuation c rest token : assembly_punctuation c = Some token ->
    assembly_lexical_unit (String c rest) (Some token) rest
| AssemblyUnitComment body rest : assembly_all assembly_comment_char body ->
    assembly_stopped assembly_comment_char rest ->
    assembly_lexical_unit (String (ascii_of_nat 64) (body ++ rest)) None rest
| AssemblyUnitName c body rest : assembly_name_start c = true ->
    assembly_all assembly_name_continue body ->
    assembly_stopped assembly_name_continue rest ->
    assembly_lexical_unit (String c (body ++ rest))
      (Some (AsmLexName (String c body))) rest
| AssemblyUnitInteger literal value rest : assembly_decimal_literal literal value ->
    assembly_numeric_boundary rest = true ->
    assembly_lexical_unit (literal ++ rest) (Some (AsmLexInteger value)) rest.

Inductive assembly_lexical_sequence : string -> list assembly_lexeme -> Prop :=
| AssemblySequenceEmpty : assembly_lexical_sequence EmptyString []
| AssemblySequenceErase input rest tokens : assembly_lexical_unit input None rest ->
    assembly_lexical_sequence rest tokens -> assembly_lexical_sequence input tokens
| AssemblySequenceEmit input rest token tokens :
    assembly_lexical_unit input (Some token) rest ->
    assembly_lexical_sequence rest tokens ->
    assembly_lexical_sequence input (token :: tokens).

Definition assembly_read_unsigned digits rest : option (option assembly_lexeme * string) :=
  match digits with
  | EmptyString => None
  | String _ _ => if assembly_numeric_boundary rest
      then Some (Some (AsmLexInteger (assembly_decimal_fold digits 0)), rest)
      else None
  end.

Definition assembly_next c tail : option (option assembly_lexeme * string) :=
  if assembly_space c then Some (None, tail) else
  match assembly_punctuation c with
  | Some token => Some (Some token, tail)
  | None =>
    if Ascii.eqb c (ascii_of_nat 64) then
      let '(_, rest) := assembly_span assembly_comment_char tail in Some (None, rest)
    else if assembly_name_start c then
      let '(body, rest) := assembly_span assembly_name_continue tail in
      Some (Some (AsmLexName (String c body)), rest)
    else if assembly_digit c then
      let '(body, rest) := assembly_span assembly_digit tail in
      assembly_read_unsigned (String c body) rest
    else if Ascii.eqb c (ascii_of_nat 43) || Ascii.eqb c (ascii_of_nat 45) then
      let '(digits, rest) := assembly_span assembly_digit tail in
      match digits with
      | EmptyString => None
      | String _ _ => if assembly_numeric_boundary rest then
          let value := assembly_decimal_fold digits 0 in
          Some (Some (AsmLexInteger (if Ascii.eqb c (ascii_of_nat 45)
            then (- value)%Z else value)), rest)
          else None
      end
    else None
  end.

Lemma assembly_next_consumes c tail token rest :
  assembly_next c tail = Some (token, rest) ->
  (String.length rest <= String.length tail)%nat.
Proof.
  unfold assembly_next. destruct (assembly_space c); [intros H; inversion H; lia|].
  destruct (assembly_punctuation c); [intros H; inversion H; lia|].
  destruct (Ascii.eqb c (ascii_of_nat 64)).
  - destruct (assembly_span assembly_comment_char tail) as [body suffix] eqn:Hs.
    intros H; inversion H; subst. eapply assembly_span_suffix_length; eauto.
  - destruct (assembly_name_start c).
    + destruct (assembly_span assembly_name_continue tail) as [body suffix] eqn:Hs.
      intros H; inversion H; subst. eapply assembly_span_suffix_length; eauto.
    + destruct (assembly_digit c).
      * destruct (assembly_span assembly_digit tail) as [body suffix] eqn:Hs.
        unfold assembly_read_unsigned. destruct (assembly_numeric_boundary suffix); try discriminate.
        intros H; inversion H; subst. eapply assembly_span_suffix_length; eauto.
      * destruct (Ascii.eqb c (ascii_of_nat 43) || Ascii.eqb c (ascii_of_nat 45)); try discriminate.
        destruct (assembly_span assembly_digit tail) as [digits suffix] eqn:Hs.
        destruct digits; try discriminate. destruct (assembly_numeric_boundary suffix); try discriminate.
        intros H; inversion H; subst. eapply assembly_span_suffix_length; eauto.
Qed.

Lemma assembly_next_sound c tail token rest :
  assembly_next c tail = Some (token, rest) ->
  assembly_lexical_unit (String c tail) token rest.
Proof.
  unfold assembly_next. destruct (assembly_space c) eqn:Hspace.
  - intros H; inversion H; subst; constructor; assumption.
  - destruct (assembly_punctuation c) as [punct|] eqn:Hp.
    + intros H; inversion H; subst; constructor; assumption.
    + destruct (Ascii.eqb c (ascii_of_nat 64)) eqn:Hcomment.
      * apply Ascii.eqb_eq in Hcomment; subst c.
        destruct (assembly_span assembly_comment_char tail) as [body suffix] eqn:Hs.
        intros H; inversion H; subst token rest.
        apply assembly_span_spec in Hs; destruct Hs as [-> [Ha Hb]]. constructor; assumption.
      * destruct (assembly_name_start c) eqn:Hname.
        -- destruct (assembly_span assembly_name_continue tail) as [body suffix] eqn:Hs.
           intros H; inversion H; subst token rest.
           apply assembly_span_spec in Hs; destruct Hs as [-> [Ha Hb]]. constructor; assumption.
        -- destruct (assembly_digit c) eqn:Hdigit.
           ++ destruct (assembly_span assembly_digit tail) as [body suffix] eqn:Hs.
              unfold assembly_read_unsigned. destruct (assembly_numeric_boundary suffix) eqn:Hb; try discriminate.
              intros H; inversion H; subst token rest.
              apply assembly_span_spec in Hs; destruct Hs as [-> [Ha Hs]].
              change (assembly_lexical_unit ((String c body) ++ suffix)
                (Some (AsmLexInteger (assembly_decimal_fold (String c body) 0))) suffix).
              constructor; [constructor; [discriminate|apply assembly_decimal_fold_sound; constructor; assumption]|assumption].
           ++ destruct (Ascii.eqb c (ascii_of_nat 43) || Ascii.eqb c (ascii_of_nat 45)) eqn:Hsign; try discriminate.
              destruct (assembly_span assembly_digit tail) as [digits suffix] eqn:Hs.
              destruct digits as [|d ds]; try discriminate.
              destruct (assembly_numeric_boundary suffix) eqn:Hb; try discriminate.
              intros H; inversion H; subst token rest.
              apply assembly_span_spec in Hs; destruct Hs as [-> [Ha Hs]].
              destruct (Ascii.eqb c (ascii_of_nat 45)) eqn:Hminus.
              ** apply Ascii.eqb_eq in Hminus; subst c.
                 change (assembly_lexical_unit
                   ((String (ascii_of_nat 45) (String d ds)) ++ suffix)
                   (Some (AsmLexInteger (- assembly_decimal_fold (String d ds) 0))) suffix).
                 constructor; [apply AssemblyNegative; [discriminate|apply assembly_decimal_fold_sound; assumption]|assumption].
              ** apply Bool.orb_true_iff in Hsign; destruct Hsign as [Hplus|Hbad]; [|congruence].
                 apply Ascii.eqb_eq in Hplus; subst c.
                 change (assembly_lexical_unit
                   ((String (ascii_of_nat 43) (String d ds)) ++ suffix)
                   (Some (AsmLexInteger (assembly_decimal_fold (String d ds) 0))) suffix).
                 constructor; [apply AssemblyPositive; [discriminate|apply assembly_decimal_fold_sound; assumption]|assumption].
Qed.

Fixpoint assembly_lex_fuel fuel input : numeric_input_result (list assembly_lexeme) :=
  match fuel with
  | O => NumericInputUnsupported
  | S remaining => match input with
      | EmptyString => NumericInputDecoded []
      | String c tail => match assembly_next c tail with
          | None => NumericInputInvalid
          | Some (token, rest) => match assembly_lex_fuel remaining rest with
              | NumericInputDecoded tokens => NumericInputDecoded
                  (match token with None => tokens | Some t => t :: tokens end)
              | NumericInputInvalid => NumericInputInvalid
              | NumericInputUnsupported => NumericInputUnsupported
              end
          end
      end
  end.

Definition assembly_lex input := assembly_lex_fuel (S (String.length input)) input.

Lemma assembly_lex_fuel_sound fuel input tokens :
  assembly_lex_fuel fuel input = NumericInputDecoded tokens ->
  assembly_lexical_sequence input tokens.
Proof.
  revert input tokens; induction fuel as [|fuel IH]; intros input tokens H; [discriminate|].
  destruct input as [|c tail].
  - cbn [assembly_lex_fuel] in H; inversion H; constructor.
  - cbn [assembly_lex_fuel] in H.
    destruct (assembly_next c tail) as [[token rest]|] eqn:Hnext; try discriminate.
    destruct (assembly_lex_fuel fuel rest) as [suffix| |] eqn:Hsuffix; try discriminate.
    destruct token as [token|]; inversion H; subst tokens.
    + eapply AssemblySequenceEmit; [eapply assembly_next_sound; eauto|eapply IH; eauto].
    + eapply AssemblySequenceErase; [eapply assembly_next_sound; eauto|eapply IH; eauto].
Qed.

Lemma assembly_lex_fuel_sufficient fuel input :
  (String.length input < fuel)%nat ->
  assembly_lex_fuel fuel input <> NumericInputUnsupported.
Proof.
  revert input; induction fuel as [|fuel IH]; intros input Hlength; [lia|].
  destruct input as [|c tail]; [discriminate|].
  cbn [assembly_lex_fuel]. destruct (assembly_next c tail) as [[token rest]|] eqn:Hnext; [|discriminate].
  pose proof (assembly_next_consumes _ _ _ _ Hnext) as Hrest.
  assert (Hfuel : (String.length rest < fuel)%nat) by (cbn in Hlength; lia).
  specialize (IH rest Hfuel).
  destruct (assembly_lex_fuel fuel rest); [destruct token| |]; congruence.
Qed.

Theorem assembly_lex_complete_consumption input tokens :
  assembly_lex input = NumericInputDecoded tokens ->
  assembly_lexical_sequence input tokens.
Proof. apply assembly_lex_fuel_sound. Qed.

Theorem assembly_lex_never_exhausts input : assembly_lex input <> NumericInputUnsupported.
Proof. apply assembly_lex_fuel_sufficient; lia. Qed.

Theorem assembly_lex_name_maximal input name rest :
  assembly_lexical_unit input (Some (AsmLexName name)) rest ->
  exists c body, name = String c body /\ input = name ++ rest /\
    assembly_name_start c = true /\ assembly_all assembly_name_continue body /\
    assembly_stopped assembly_name_continue rest.
Proof.
  intros H; inversion H; subst.
  - match goal with Hp : assembly_punctuation _ = _ |- _ =>
      unfold assembly_punctuation in Hp;
      repeat match type of Hp with context [if ?b then _ else _] => destruct b end; discriminate
    end.
  - exists c, body; repeat split; auto.
Qed.

Theorem assembly_lex_integer_literal input value rest :
  assembly_lexical_unit input (Some (AsmLexInteger value)) rest ->
  exists literal, input = literal ++ rest /\
    assembly_decimal_literal literal value /\ assembly_numeric_boundary rest = true.
Proof.
  intros H; inversion H; subst.
  - match goal with Hp : assembly_punctuation _ = _ |- _ =>
      unfold assembly_punctuation in Hp;
      repeat match type of Hp with context [if ?b then _ else _] => destruct b end; discriminate
    end.
  - exists literal; auto.
Qed.

Theorem assembly_lex_erasure_classes input rest :
  assembly_lexical_unit input None rest ->
  (exists c, input = String c rest /\ assembly_space c = true) \/
  (exists body, input = String (ascii_of_nat 64) (body ++ rest) /\
     assembly_all assembly_comment_char body /\ assembly_stopped assembly_comment_char rest).
Proof. intros H; inversion H; subst; [left; eauto|right; eauto]. Qed.
