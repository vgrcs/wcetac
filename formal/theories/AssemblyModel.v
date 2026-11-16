(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Independent local-memory model for the assembly numeric profile.  The
   profile-2 header cannot be confused with typed numeric profile 1.  The entry
   name is carried as exact, length-framed ASCII codepoints, not escaped source.
   Image base and selected entry label remain separate semantic quantities. *)
From Stdlib Require Import List String Ascii Bool Arith ZArith QArith Lia.
From WcetProof Require Import Wire NumericInputWire CollectingInputWire
  Word32 LocalMachineProgram CollectingFinite AssemblyLex.
Import ListNotations.
Local Open Scope Z_scope.

Record assembly_model_input := AssemblyModelInput {
  assembly_model_parameters : local_machine_parameters;
  assembly_model_registers : list signed_interval;
  assembly_model_base : Z;
  assembly_model_entry : string
}.

Definition assembly_entry_admitted entry := match entry with
  | EmptyString => true
  | String _ _ => match assembly_lex entry with
      | NumericInputDecoded [AsmLexName name] => String.eqb name entry
      | _ => false
      end
  end.
Definition assembly_model_admitted model :=
  local_machine_parameters_admitted (assembly_model_parameters model) &&
  collecting_finite_registers_admitb (assembly_model_registers model) &&
  assembly_entry_admitted (assembly_model_entry model).

Definition assembly_read_ascii : parser ascii :=
  letp code := read_z in fun rest =>
  if (0 <=? code) && (code <=? 127) then
    Some (ascii_of_nat (Z.to_nat code), rest) else None.
Fixpoint assembly_read_string count : parser string := match count with
  | O => preturn EmptyString
  | S remaining => letp c := assembly_read_ascii in
      letp rest := assembly_read_string remaining in preturn (String c rest)
  end.
Definition assembly_read_model_body : parser assembly_model_input :=
  letp capacity := read_nat in letp delay := read_q in
  letp registers := read_many 16 collecting_read_interval in
  letp base := read_z in letp size := read_size in
  letp entry := assembly_read_string size in
  preturn (AssemblyModelInput (LocalMachineParameters capacity delay) registers base entry).

Definition assembly_decode_model bytes : numeric_input_result assembly_model_input :=
  match wire_integers (wire_words bytes []) with
  | Some (magic :: version :: profile :: body) =>
      if Z.eqb magic 57435052 then
        if Z.eqb version 1 && Z.eqb profile 2 then
          match assembly_read_model_body body with
          | Some (model, []) => if assembly_model_admitted model
              then NumericInputDecoded model else NumericInputInvalid
          | _ => NumericInputInvalid
          end
        else NumericInputUnsupported
      else NumericInputInvalid
  | _ => NumericInputInvalid
  end.

Fixpoint assembly_string_tokens input : list Z := match input with
  | EmptyString => []
  | String c rest => Z.of_nat (nat_of_ascii c) :: assembly_string_tokens rest
  end.
Definition assembly_model_body_tokens model :=
  [Z.of_nat (local_machine_capacity (assembly_model_parameters model));
   Qnum (local_machine_delay (assembly_model_parameters model));
   Zpos (Qden (local_machine_delay (assembly_model_parameters model)))] ++
  List.concat (map collecting_interval_tokens (assembly_model_registers model)) ++
  [assembly_model_base model; Z.of_nat (String.length (assembly_model_entry model))] ++
  assembly_string_tokens (assembly_model_entry model).
Definition assembly_model_tokens model :=
  [57435052;1;2] ++ assembly_model_body_tokens model.
Definition assembly_ascii_string input :=
  assembly_all (fun c => (nat_of_ascii c <=? 127)%nat) input.

Lemma assembly_read_ascii_preserves_literal input c rest :
  assembly_read_ascii input = Some (c,rest) ->
  input = Z.of_nat (nat_of_ascii c) :: rest /\ (nat_of_ascii c <= 127)%nat.
Proof.
  destruct input as [|code tail]; [discriminate|].
  unfold assembly_read_ascii,pbind,read_z.
  destruct ((0 <=? code) && (code <=? 127)) eqn:Hrange; [|discriminate].
  apply andb_true_iff in Hrange as [Hlower Hupper].
  apply Z.leb_le in Hlower,Hupper.
  intros H; inversion H; subst c rest.
  assert (Hnat : (Z.to_nat code < 256)%nat) by lia.
  rewrite nat_ascii_embedding by exact Hnat.
  rewrite Z2Nat.id by assumption. split; [reflexivity|lia].
Qed.

Lemma assembly_read_ascii_literal c rest :
  (nat_of_ascii c <= 127)%nat ->
  assembly_read_ascii (Z.of_nat (nat_of_ascii c) :: rest) = Some (c,rest).
Proof.
  intros Hbound; unfold assembly_read_ascii,pbind,read_z.
  assert (Hlower : (0 <=? Z.of_nat (nat_of_ascii c)) = true)
    by (apply Z.leb_le; lia).
  assert (Hupper : (Z.of_nat (nat_of_ascii c) <=? 127) = true)
    by (apply Z.leb_le; lia).
  now rewrite Hlower,Hupper,Nat2Z.id,ascii_nat_embedding.
Qed.

Lemma assembly_string_tokens_length entry :
  List.length (assembly_string_tokens entry) = String.length entry.
Proof. induction entry; cbn; congruence. Qed.

Lemma assembly_read_string_preserves_literals count input entry rest :
  assembly_read_string count input = Some (entry,rest) ->
  String.length entry = count /\ input = assembly_string_tokens entry ++ rest /\
  assembly_ascii_string entry.
Proof.
  revert input entry rest; induction count as [|count IH]; intros input entry rest.
  - cbn [assembly_read_string preturn]; intros H; inversion H; subst.
    repeat split; constructor.
  - cbn [assembly_read_string]; unfold pbind.
    destruct (assembly_read_ascii input) as [[c tail]|] eqn:Hc; [|discriminate].
    destruct (assembly_read_string count tail) as [[suffix remaining]|] eqn:Hs; [|discriminate].
    cbn [preturn]; intros H; inversion H; subst entry remaining.
    apply assembly_read_ascii_preserves_literal in Hc as [Hinput Hbound].
    apply IH in Hs as [Hlength [Htail Hascii]].
    repeat split.
    + cbn; now rewrite Hlength.
    + cbn [assembly_string_tokens app]; now rewrite Hinput,Htail.
    + constructor; [apply Nat.leb_le; assumption|assumption].
Qed.

Lemma assembly_read_string_literal entry rest : assembly_ascii_string entry ->
  assembly_read_string (String.length entry) (assembly_string_tokens entry ++ rest) =
    Some (entry,rest).
Proof.
  intros H; induction H as [|c tail Hbound Htail IH]; [reflexivity|].
  cbn [String.length assembly_string_tokens app assembly_read_string].
  unfold pbind at 1; rewrite assembly_read_ascii_literal by (now apply Nat.leb_le).
  unfold pbind at 1; now rewrite IH.
Qed.

Lemma assembly_read_size_preserves_literal input count rest :
  read_size input = Some (count,rest) -> input = Z.of_nat count :: rest.
Proof.
  destruct input as [|value tail]; [discriminate|]. rewrite read_size_reference; unfold pbind,read_z.
  destruct ((0 <=? value) && (value <=? Z.of_nat (List.length tail))) eqn:Hrange; [|discriminate].
  apply andb_true_iff in Hrange as [Hnonnegative _]; apply Z.leb_le in Hnonnegative.
  intros H; inversion H; subst count rest. now rewrite Z2Nat.id.
Qed.

Theorem assembly_model_body_preserves_literals tokens model rest :
  assembly_read_model_body tokens = Some (model,rest) ->
  List.length (assembly_model_registers model) = 16%nat /\
  assembly_ascii_string (assembly_model_entry model) /\
  tokens = assembly_model_body_tokens model ++ rest.
Proof.
  unfold assembly_read_model_body,pbind.
  destruct (read_nat tokens) as [[capacity input1]|] eqn:Hcapacity; [|discriminate].
  destruct (read_q input1) as [[delay input2]|] eqn:Hdelay; [|discriminate].
  destruct (read_many 16 collecting_read_interval input2) as [[registers input3]|] eqn:Hregisters; [|discriminate].
  destruct (read_z input3) as [[base input4]|] eqn:Hbase; [|discriminate].
  destruct (read_size input4) as [[size input5]|] eqn:Hsize; [|discriminate].
  destruct (assembly_read_string size input5) as [[entry remaining]|] eqn:Hentry; [|discriminate].
  cbn [preturn]; intros H; inversion H; subst model remaining.
  apply collecting_input_read_nat_exact in Hcapacity.
  apply collecting_input_read_q_exact in Hdelay.
  apply collecting_intervals_preserve_literals in Hregisters as [Hlength Hregisters].
  apply numeric_z_preserves_literal in Hbase.
  apply assembly_read_size_preserves_literal in Hsize.
  apply assembly_read_string_preserves_literals in Hentry as [Hsize' [Hentry Hascii]].
  repeat split; try assumption.
  unfold assembly_model_body_tokens; cbn [assembly_model_parameters assembly_model_registers
    assembly_model_base assembly_model_entry local_machine_capacity local_machine_delay app].
  rewrite Hcapacity,Hdelay,Hregisters,Hbase,Hsize,Hentry,<-Hsize'.
  now rewrite <- !app_assoc.
Qed.

Theorem assembly_model_body_parse_literal model rest :
  List.length (assembly_model_registers model) = 16%nat ->
  assembly_ascii_string (assembly_model_entry model) ->
  assembly_read_model_body (assembly_model_body_tokens model ++ rest) = Some (model,rest).
Proof.
  destruct model as [parameters registers base entry]; destruct parameters as [capacity delay].
  cbn [assembly_model_registers assembly_model_entry]; intros Hlength Hascii.
  unfold assembly_model_body_tokens; cbn [assembly_model_parameters assembly_model_registers
    assembly_model_base assembly_model_entry local_machine_capacity local_machine_delay app].
  rewrite <- !app_assoc.
  unfold assembly_read_model_body,pbind at 1.
  rewrite collecting_input_read_nat_literal.
  unfold pbind at 1; rewrite collecting_input_read_q_literal.
  unfold pbind at 1; rewrite <- Hlength,collecting_intervals_parse_literal.
  cbn [app pbind read_z].
  unfold pbind at 1.
  rewrite collecting_input_read_size_literal.
  - unfold pbind at 1; rewrite assembly_read_string_literal by assumption; reflexivity.
  - rewrite length_app,assembly_string_tokens_length; lia.
Qed.

Theorem assembly_decode_model_sound bytes model :
  assembly_decode_model bytes = NumericInputDecoded model ->
  wire_integers (wire_words bytes []) = Some (assembly_model_tokens model) /\
  assembly_model_admitted model = true /\
  List.length (assembly_model_registers model) = 16%nat /\
  assembly_ascii_string (assembly_model_entry model).
Proof.
  unfold assembly_decode_model.
  destruct (wire_integers (wire_words bytes [])) as [tokens|] eqn:Hbytes; [|discriminate].
  destruct tokens as [|magic [|version [|profile body]]]; try discriminate.
  destruct (Z.eqb magic 57435052) eqn:Hmagic; [|discriminate].
  destruct (Z.eqb version 1 && Z.eqb profile 2) eqn:Hheader; [|discriminate].
  destruct (assembly_read_model_body body) as [[decoded rest]|] eqn:Hbody; [|discriminate].
  destruct rest; [|discriminate].
  destruct (assembly_model_admitted decoded) eqn:Hadmit; [|discriminate].
  intros H; inversion H; subst decoded.
  apply Z.eqb_eq in Hmagic; apply andb_true_iff in Hheader as [Hversion Hprofile].
  apply Z.eqb_eq in Hversion,Hprofile; subst magic version profile.
  apply assembly_model_body_preserves_literals in Hbody as [Hlength [Hascii Hbody]].
  rewrite app_nil_r in Hbody; subst body.
  repeat split; assumption || reflexivity.
Qed.

Theorem assembly_decode_model_admission bytes model :
  assembly_decode_model bytes = NumericInputDecoded model ->
  local_machine_parameters_admitted (assembly_model_parameters model) = true /\
  collecting_finite_registers_admitb (assembly_model_registers model) = true /\
  assembly_entry_admitted (assembly_model_entry model) = true.
Proof.
  intros H; apply assembly_decode_model_sound in H as [_ [H _]].
  unfold assembly_model_admitted in H; rewrite !andb_true_iff in H; tauto.
Qed.

Theorem assembly_decode_model_full_consumption bytes model :
  assembly_decode_model bytes = NumericInputDecoded model ->
  exists body,
    wire_integers (wire_words bytes []) = Some (57435052::1::2::body) /\
    assembly_read_model_body body = Some (model,[]).
Proof.
  intros H; apply assembly_decode_model_sound in H as [Hbytes [_ [Hlength Hascii]]].
  exists (assembly_model_body_tokens model); split; [exact Hbytes|].
  rewrite <- (app_nil_r (assembly_model_body_tokens model)) at 1.
  now apply assembly_model_body_parse_literal.
Qed.

Theorem assembly_model_serialized_decode bytes model :
  wire_integers (wire_words bytes []) = Some (assembly_model_tokens model) ->
  List.length (assembly_model_registers model) = 16%nat ->
  assembly_ascii_string (assembly_model_entry model) ->
  assembly_model_admitted model = true ->
  assembly_decode_model bytes = NumericInputDecoded model.
Proof.
  intros Hbytes Hlength Hascii Hadmitted. unfold assembly_decode_model.
  rewrite Hbytes. cbn [assembly_model_tokens app Z.eqb Pos.eqb andb].
  rewrite <- (app_nil_r (assembly_model_body_tokens model)) at 1.
  rewrite assembly_model_body_parse_literal by assumption.
  now rewrite Hadmitted.
Qed.

Theorem assembly_entry_admitted_literal entry : assembly_entry_admitted entry = true ->
  entry = EmptyString \/ assembly_lex entry = NumericInputDecoded [AsmLexName entry].
Proof.
  destruct entry as [|c tail]; [auto|]. unfold assembly_entry_admitted.
  destruct (assembly_lex (String c tail)) as [tokens| |] eqn:Htokens; try discriminate.
  destruct tokens as [|token tokens]; [discriminate|].
  destruct token; try discriminate. destruct tokens; [|discriminate].
  intros H; apply String.eqb_eq in H; subst. right; reflexivity.
Qed.

Lemma assembly_name_start_ascii c : assembly_name_start c = true ->
  (nat_of_ascii c <= 127)%nat.
Proof.
  unfold assembly_name_start,assembly_ascii_between.
  rewrite !orb_true_iff. intros [[Hupper|Hlower]|Hsymbol].
  - apply andb_true_iff in Hupper as [_ Hupper]; apply Nat.leb_le in Hupper; lia.
  - apply andb_true_iff in Hlower as [_ Hlower]; apply Nat.leb_le in Hlower; lia.
  - cbn [map existsb] in Hsymbol. rewrite !orb_true_iff in Hsymbol.
    destruct Hsymbol as [H|[H|[H|[H|H]]]]; try discriminate;
      apply Ascii.eqb_eq in H; subst c; vm_compute; lia.
Qed.

Lemma assembly_name_continue_ascii c : assembly_name_continue c = true ->
  (nat_of_ascii c <= 127)%nat.
Proof.
  unfold assembly_name_continue; rewrite orb_true_iff; intros [H|H].
  - now apply assembly_name_start_ascii.
  - unfold assembly_digit,assembly_ascii_between in H.
    apply andb_true_iff in H as [_ H]; apply Nat.leb_le in H; lia.
Qed.

Lemma assembly_name_unit_ascii input name rest :
  assembly_lexical_unit input (Some (AsmLexName name)) rest -> assembly_ascii_string name.
Proof.
  intros H; apply assembly_lex_name_maximal in H as [c [body [-> [_ [Hc [Hbody _]]]]]].
  constructor; [apply Nat.leb_le; now apply assembly_name_start_ascii|].
  induction Hbody; constructor; auto.
  apply Nat.leb_le; now apply assembly_name_continue_ascii.
Qed.

Lemma assembly_lexical_names_ascii input tokens : assembly_lexical_sequence input tokens ->
  forall name, In (AsmLexName name) tokens -> assembly_ascii_string name.
Proof.
  intros H; induction H; intros name Hin.
  - contradiction.
  - eauto.
  - destruct Hin as [Heq|Hin]; [subst token; eapply assembly_name_unit_ascii; eauto|eauto].
Qed.

Theorem assembly_entry_admitted_ascii entry : assembly_entry_admitted entry = true ->
  assembly_ascii_string entry.
Proof.
  intros H; apply assembly_entry_admitted_literal in H as [->|H].
  - constructor.
  - apply assembly_lex_complete_consumption in H.
    eapply assembly_lexical_names_ascii; [exact H|now left].
Qed.

Theorem assembly_model_valid_serialized_decode bytes model :
  wire_integers (wire_words bytes []) = Some (assembly_model_tokens model) ->
  assembly_model_admitted model = true ->
  assembly_decode_model bytes = NumericInputDecoded model.
Proof.
  intros Hbytes Hadmit; apply assembly_model_serialized_decode; try assumption.
  - unfold assembly_model_admitted in Hadmit.
    apply andb_true_iff in Hadmit as [H _]; apply andb_true_iff in H as [_ H].
    unfold collecting_finite_registers_admitb in H.
    apply andb_true_iff in H as [H _]; now apply Nat.eqb_eq.
  - apply assembly_entry_admitted_ascii.
    unfold assembly_model_admitted in Hadmit; now apply andb_true_iff in Hadmit as [_ H].
Qed.
