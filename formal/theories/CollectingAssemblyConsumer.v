(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Verified assembly frontend for the established collecting numeric profile.
   The kernel lexes, parses the complete source and loads its typed image.
   Evidence binds that canonical image and the independently supplied model.
   This extends the input language, not the machine or its timing assumptions. *)
From Stdlib Require Import List String Bool Arith ZArith QArith.
From WcetProof Require Import Wire NumericInputWire MachineProgram
  LocalMachineProgram CollectingFinite CollectingInvariant CollectingCertificate
  CollectingFiniteCertificate CollectingInputWire CollectingCertificateWire
  CollectingIndexed CollectingBudget CollectingByteConsumer
  AssemblySyntax AssemblyLex AssemblyParse AssemblyLayout AssemblyModel.
Import ListNotations.
Local Open Scope Z_scope.

Definition collecting_assembly_decode_inputs source model_bytes :=
  match assembly_parse_source source, assembly_decode_model model_bytes with
  | NumericInputDecoded statements, NumericInputDecoded model =>
      match assembly_load (assembly_model_base model) (assembly_model_entry model) statements with
      | NumericInputDecoded program => NumericInputDecoded
          (CollectingIndependentInput program (assembly_model_parameters model)
            (assembly_model_registers model))
      | NumericInputInvalid => NumericInputInvalid
      | NumericInputUnsupported => NumericInputUnsupported end
  | NumericInputInvalid, _ | _, NumericInputInvalid => NumericInputInvalid
  | _, _ => NumericInputUnsupported end.

Definition collecting_assembly_certificate_tokens packet :=
  [57434343; 3; 2] ++ collecting_certificate_body_tokens packet.
Definition collecting_assembly_decode_certificate_tokens tokens := match tokens with
  | magic :: version :: profile :: body =>
      if Z.eqb magic 57434343 then
        if Z.eqb version 3 && Z.eqb profile 2 then
          match collecting_read_certificate_packet body with
          | Some (packet, []) => NumericInputDecoded packet | _ => NumericInputInvalid end
        else NumericInputUnsupported
      else NumericInputInvalid
  | _ => NumericInputInvalid end.
Definition collecting_assembly_decode_certificate bytes :=
  match wire_integers (wire_words bytes []) with
  | Some tokens => collecting_assembly_decode_certificate_tokens tokens
  | None => NumericInputInvalid end.

Definition collecting_assembly_packet_bound input model_bytes packet :=
  match wire_integers (wire_words model_bytes []) with
  | Some model_tokens =>
      wire_integer_list_equal (collecting_program_tokens (collecting_input_program input))
        (collecting_packet_program_tokens packet) &&
      wire_integer_list_equal model_tokens (collecting_packet_model_tokens packet)
  | None => false end.

Definition collecting_assembly_check_bytes_with_work limits source model_bytes certificate_bytes :=
  if collecting_documents_within limits source model_bytes certificate_bytes then
    match collecting_assembly_decode_inputs source model_bytes,
      collecting_assembly_decode_certificate certificate_bytes with
    | NumericInputDecoded input, NumericInputDecoded packet =>
        if collecting_assembly_packet_bound input model_bytes packet then
          if collecting_work_within limits (collecting_packet_certificate packet) then
            collecting_check_input_with_work input (collecting_packet_certificate packet)
          else (CollectingUnknown, collecting_indexed_zero_work)
        else (CollectingInvalidEvidence, collecting_indexed_zero_work)
    | NumericInputInvalid, _ | _, NumericInputInvalid =>
        (CollectingInvalidEvidence, collecting_indexed_zero_work)
    | _, _ => (CollectingUnknown, collecting_indexed_zero_work) end
  else (CollectingUnknown, collecting_indexed_zero_work).
Definition collecting_assembly_check_bytes limits source model_bytes certificate_bytes :=
  fst (collecting_assembly_check_bytes_with_work limits source model_bytes certificate_bytes).

(* The meaning is stated in the independent lexical, grammar and layout
   relations. No producer parser, supplied typed image or reachable-annotation
   premise substitutes for this source-to-machine connection. *)
Definition collecting_assembly_input_meaning source model_bytes input : Prop :=
  exists model lexemes statements symbols references,
    wire_integers (wire_words model_bytes []) = Some (assembly_model_tokens model) /\
    assembly_model_admitted model = true /\
    assembly_lexical_sequence source lexemes /\
    assembly_grammar_meaning lexemes statements /\
    collecting_input_parameters input = assembly_model_parameters model /\
    collecting_input_registers input = assembly_model_registers model /\
    machine_program_entry (collecting_input_program input) = assembly_model_base model /\
    asm_layout_meaning (assembly_model_base model) statements
      (machine_program_code (collecting_input_program input)) symbols references /\
    NoDup (map fst symbols) /\
    Forall (fun name => exists address, In (name,address) symbols) references /\
    asm_entry_meaning (assembly_model_base model) (assembly_model_entry model)
      (machine_program_code (collecting_input_program input)) symbols.

Local Opaque assembly_parse_source_with_fuel assembly_parse_source assembly_grammar_meaning
  assembly_lex assembly_decode_model assembly_load.

Theorem collecting_assembly_decode_checked source model_bytes input :
  collecting_assembly_decode_inputs source model_bytes = NumericInputDecoded input ->
  exists statements model,
    assembly_parse_source source = NumericInputDecoded statements /\
    assembly_decode_model model_bytes = NumericInputDecoded model /\
    assembly_load (assembly_model_base model) (assembly_model_entry model) statements =
      NumericInputDecoded (collecting_input_program input) /\
    collecting_input_parameters input = assembly_model_parameters model /\
    collecting_input_registers input = assembly_model_registers model.
Proof.
  unfold collecting_assembly_decode_inputs.
  destruct (assembly_parse_source source) as [statements| |] eqn:Hp;
    destruct (assembly_decode_model model_bytes) as [model| |] eqn:Hm; try discriminate.
  destruct (assembly_load (assembly_model_base model) (assembly_model_entry model) statements)
    as [program| |] eqn:Hl; try discriminate.
  intro H; inversion H; subst input; exists statements,model; repeat split; assumption || reflexivity.
Qed.

Theorem collecting_assembly_decode_sound source model_bytes input :
  collecting_assembly_decode_inputs source model_bytes = NumericInputDecoded input ->
  collecting_assembly_input_meaning source model_bytes input /\ collecting_input_admitted input = true.
Proof.
  intro H; apply collecting_assembly_decode_checked in H
    as [statements [model [Hp [Hm [Hl [Hparameters Hregisters]]]]]].
  pose proof (assembly_decode_model_sound _ _ Hm) as [Htokens [Hadmit Hrest]].
  pose proof (assembly_load_sound _ _ _ _ Hl) as
    [symbols [references [Hbase [Hprogram [Hlayout [Hunique [Hrefs Hentry]]]]]]].
  assert (Hparse : exists lexemes, assembly_lex source = NumericInputDecoded lexemes /\
    assembly_grammar_meaning lexemes statements).
  { apply (assembly_parse_source_checked (assembly_default_parser_fuel source) source statements).
    exact Hp. }
  destruct Hparse as [lexemes [Hlex Hgrammar]].
  split.
  - exists model,lexemes,statements,symbols,references; repeat split; try assumption.
    eapply assembly_lex_complete_consumption; exact Hlex.
  - unfold collecting_input_admitted; rewrite Hprogram,Hparameters,Hregisters.
    unfold assembly_model_admitted in Hadmit.
    rewrite !andb_true_iff in Hadmit |- *; tauto.
Qed.

Theorem collecting_assembly_certificate_roundtrip packet :
  collecting_finite_certificate_shape (collecting_packet_certificate packet) = true ->
  collecting_assembly_decode_certificate_tokens (collecting_assembly_certificate_tokens packet) =
    NumericInputDecoded packet.
Proof.
  intro H; unfold collecting_assembly_decode_certificate_tokens,collecting_assembly_certificate_tokens.
  cbn [app Z.eqb Pos.eqb andb].
  pose proof (collecting_certificate_packet_parse_literal packet [] H) as Hp.
  rewrite app_nil_r in Hp; now rewrite Hp.
Qed.

Lemma collecting_assembly_packet_bound_exact input model_bytes packet :
  collecting_assembly_packet_bound input model_bytes packet = true ->
  collecting_packet_program_tokens packet = collecting_program_tokens (collecting_input_program input) /\
  wire_integers (wire_words model_bytes []) = Some (collecting_packet_model_tokens packet).
Proof.
  unfold collecting_assembly_packet_bound.
  destruct (wire_integers (wire_words model_bytes [])) as [tokens|] eqn:H; [|discriminate].
  rewrite andb_true_iff,!wire_integer_list_equal_spec; intros [-> ->]; auto.
Qed.

Theorem collecting_assembly_bytes_accepted_checked limits source model_bytes certificate_bytes bound :
  collecting_assembly_check_bytes limits source model_bytes certificate_bytes = CollectingAccepted bound ->
  exists input packet,
    collecting_documents_within limits source model_bytes certificate_bytes = true /\
    collecting_assembly_decode_inputs source model_bytes = NumericInputDecoded input /\
    collecting_assembly_decode_certificate certificate_bytes = NumericInputDecoded packet /\
    collecting_assembly_packet_bound input model_bytes packet = true /\
    collecting_work_within limits (collecting_packet_certificate packet) = true /\
    fst (collecting_check_input_with_work input (collecting_packet_certificate packet)) = CollectingAccepted bound.
Proof.
  unfold collecting_assembly_check_bytes,collecting_assembly_check_bytes_with_work.
  destruct (collecting_documents_within limits source model_bytes certificate_bytes) eqn:Hd; [|discriminate].
  destruct (collecting_assembly_decode_inputs source model_bytes) as [input| |] eqn:Hi;
    destruct (collecting_assembly_decode_certificate certificate_bytes) as [packet| |] eqn:Hc; try discriminate.
  destruct (collecting_assembly_packet_bound input model_bytes packet) eqn:Hb; [|discriminate].
  destruct (collecting_work_within limits (collecting_packet_certificate packet)) eqn:Hw; [|discriminate].
  intro H; exists input,packet; repeat split; assumption.
Qed.

Theorem collecting_assembly_bytes_accepted_sound limits source model_bytes certificate_bytes bound :
  collecting_assembly_check_bytes limits source model_bytes certificate_bytes = CollectingAccepted bound ->
  exists input packet,
    collecting_assembly_input_meaning source model_bytes input /\
    collecting_assembly_decode_certificate certificate_bytes = NumericInputDecoded packet /\
    collecting_packet_program_tokens packet = collecting_program_tokens (collecting_input_program input) /\
    wire_integers (wire_words model_bytes []) = Some (collecting_packet_model_tokens packet) /\
    collecting_input_admitted input = true /\ collecting_input_execution_bound input bound.
Proof.
  intro H; apply collecting_assembly_bytes_accepted_checked in H
    as [input [packet [_ [Hi [Hc [Hb [_ Hcheck]]]]]]].
  apply collecting_assembly_decode_sound in Hi as [Hmeaning Hadmit].
  apply collecting_assembly_packet_bound_exact in Hb as [Hp Hm].
  exists input,packet; split; [exact Hmeaning|]; split; [exact Hc|]; split; [exact Hp|].
  split; [exact Hm|]; split; [exact Hadmit|].
  eapply collecting_check_input_sound; exact Hcheck.
Qed.

Theorem collecting_assembly_bytes_budget_unknown limits source model_bytes certificate_bytes :
  collecting_documents_within limits source model_bytes certificate_bytes = false ->
  collecting_assembly_check_bytes limits source model_bytes certificate_bytes = CollectingUnknown.
Proof.
  intro H; unfold collecting_assembly_check_bytes,collecting_assembly_check_bytes_with_work; now rewrite H.
Qed.

Print Assumptions collecting_assembly_decode_sound.
Print Assumptions collecting_assembly_bytes_accepted_sound.
