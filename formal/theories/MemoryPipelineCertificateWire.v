(* SPDX-License-Identifier: BSD-3-Clause
   Memory CFG certificate format 3/profile 3. Independent inputs remain separate. *)
From Stdlib Require Import List String Bool ZArith QArith Lia.
From WcetProof Require Import Wire NumericInputWire CollectingCertificateWire CfgCertificateWire
 WordMemory Word32 CollectingFinite MemoryPipelineFinite.
Import ListNotations.
Local Open Scope Z_scope.
Definition memory_read_cell : parser word_cell :=
 letp tag:=read_z in match tag with
 | 0=>preturn UninitializedWord
 | 1=>letp bounds:=collecting_read_interval in preturn (InitializedWord bounds)
 | _=>fun _=>None end.
Definition memory_cell_tokens cell := match cell with
 | UninitializedWord=>[0] | InitializedWord bounds=>[1]++collecting_interval_tokens bounds end.
Definition memory_read_value : parser memory_finite_value :=
 letp value:=cfg_read_value in letp cells:=collecting_read_list memory_read_cell in preturn(value,cells).
Definition memory_value_tokens (value:memory_finite_value) :=
 cfg_value_tokens (fst value)++collecting_list_tokens memory_cell_tokens (snd value).
Definition memory_read_annotation : parser (memory_finite_value*collecting_finite_core) :=
 letp value:=memory_read_value in letp core:=collecting_read_core in preturn(value,core).
Definition memory_annotation_tokens a := memory_value_tokens(fst a)++collecting_core_tokens(snd a).
Definition memory_read_certificate : parser memory_finite_certificate :=
 letp entry:=read_nat in
 letp annotations:=collecting_read_list memory_read_annotation in
 letp coverage:=collecting_read_list (collecting_read_list collecting_read_option_nat) in
 letp dimensions:=collecting_read_list (collecting_read_list read_nat) in
 letp projection:=collecting_read_list read_nat in
 letp value_entry:=read_nat in
 letp value_rows:=collecting_read_list memory_read_value in
 letp value_coverage:=collecting_read_list (collecting_read_list collecting_read_option_nat) in
 letp sites:=collecting_read_list read_z in
 letp terms:=collecting_read_list cfg_read_term in
 letp offsets:=collecting_read_list cfg_read_zpair in
 letp upper:=read_z in
 letp ranks:=collecting_read_list cfg_read_zpair in
 letp rank_cap:=read_z in
 letp flow:=collecting_read_flow_graph in
 letp lp:=collecting_read_flow_witness in
 preturn (MemoryFiniteCertificate entry annotations coverage dimensions projection value_entry value_rows value_coverage sites terms offsets upper ranks rank_cap flow lp).
Definition memory_certificate_body_tokens c :=
 (collecting_nat_tokens) (memory_certificate_entry c) ++
 (collecting_list_tokens memory_annotation_tokens) (memory_certificate_annotations c) ++
 (collecting_list_tokens (collecting_list_tokens collecting_option_nat_tokens)) (memory_certificate_coverage c) ++
 (collecting_list_tokens (collecting_list_tokens collecting_nat_tokens)) (memory_certificate_dimensions c) ++
 (collecting_list_tokens collecting_nat_tokens) (memory_certificate_projection c) ++
 (collecting_nat_tokens) (memory_certificate_value_entry c) ++
 (collecting_list_tokens memory_value_tokens) (memory_certificate_value_rows c) ++
 (collecting_list_tokens (collecting_list_tokens collecting_option_nat_tokens)) (memory_certificate_value_coverage c) ++
 (collecting_list_tokens collecting_z_tokens) (memory_certificate_sites c) ++
 (collecting_list_tokens cfg_term_tokens) (memory_certificate_terms c) ++
 (collecting_list_tokens cfg_zpair_tokens) (memory_certificate_offsets c) ++
 (collecting_z_tokens) (memory_certificate_upper c) ++
 (collecting_list_tokens cfg_zpair_tokens) (memory_certificate_ranks c) ++
 (collecting_z_tokens) (memory_certificate_rank_cap c) ++
 (collecting_flow_graph_tokens) (memory_certificate_flow c) ++
 (collecting_flow_witness_tokens) (memory_certificate_lp c).
Definition memory_certificate_tokens c := [57434343;3;3] ++ memory_certificate_body_tokens c.
Definition memory_decode_certificate_tokens input : numeric_input_result memory_finite_certificate :=
 match input with
 | magic::version::profile::body=>
 if Z.eqb magic 57434343 then
 if Z.eqb version 3 && Z.eqb profile 3 then
 match memory_read_certificate body with
 | Some(c,[])=>NumericInputDecoded c | _=>NumericInputInvalid end
 else NumericInputUnsupported else NumericInputInvalid
 | _=>NumericInputInvalid end.
Definition memory_decode_certificate (bytes:string) :=
 match wire_integers (wire_words bytes []) with
 | Some tokens=>memory_decode_certificate_tokens tokens | None=>NumericInputInvalid end.


Lemma memory_cell_literal cell rest : memory_read_cell(memory_cell_tokens cell++rest)=Some(cell,rest).
Proof.
 destruct cell; [reflexivity|]. unfold memory_read_cell,memory_cell_tokens; cbn [app read_z pbind].
 destruct bounds; reflexivity.
Qed.
Lemma memory_cell_tokens_nonempty cell : (1<=List.length(memory_cell_tokens cell))%nat.
Proof. destruct cell; simpl; lia. Qed.
Lemma memory_cells_literal cells rest :
 collecting_read_list memory_read_cell(collecting_list_tokens memory_cell_tokens cells++rest)=Some(cells,rest).
Proof. apply collecting_read_list_literal; [apply memory_cell_literal|apply memory_cell_tokens_nonempty]. Qed.
#[local] Hint Rewrite cfg_value_literal memory_cells_literal collecting_read_core_literal
 collecting_read_nat_literal collecting_read_nat_cons_literal collecting_read_z_literal
 cfg_term_list_literal cfg_zpair_list_literal cfg_nat_rows_literal cfg_ref_rows_literal
 collecting_read_nat_list_literal collecting_read_z_list_literal collecting_read_flow_graph_literal
 collecting_read_flow_witness_literal : memory_wire.
Ltac memory_wire_parse :=
 repeat rewrite <- app_assoc;
 repeat (progress (unfold pbind at 1; autorewrite with memory_wire; cbn [preturn app read_z])); reflexivity.
Lemma memory_value_literal value rest : memory_read_value(memory_value_tokens value++rest)=Some(value,rest).
Proof. destruct value; unfold memory_read_value,memory_value_tokens; cbn [fst snd]; memory_wire_parse. Qed.
#[local] Hint Rewrite memory_value_literal : memory_wire.
Lemma memory_annotation_literal value rest : memory_read_annotation(memory_annotation_tokens value++rest)=Some(value,rest).
Proof. destruct value; unfold memory_read_annotation,memory_annotation_tokens; cbn [fst snd]; memory_wire_parse. Qed.
Lemma memory_value_tokens_nonempty value : (1<=List.length(memory_value_tokens value))%nat.
Proof. unfold memory_value_tokens; rewrite length_app; pose proof(cfg_value_tokens_nonempty(fst value)); lia. Qed.
Lemma memory_annotation_tokens_nonempty value : (1<=List.length(memory_annotation_tokens value))%nat.
Proof. unfold memory_annotation_tokens; rewrite length_app; pose proof(memory_value_tokens_nonempty(fst value)); lia. Qed.
Lemma memory_value_list_literal values rest :
 collecting_read_list memory_read_value(collecting_list_tokens memory_value_tokens values++rest)=Some(values,rest).
Proof. apply collecting_read_list_literal; [apply memory_value_literal|apply memory_value_tokens_nonempty]. Qed.
Lemma memory_annotation_list_literal values rest :
 collecting_read_list memory_read_annotation(collecting_list_tokens memory_annotation_tokens values++rest)=Some(values,rest).
Proof. apply collecting_read_list_literal; [apply memory_annotation_literal|apply memory_annotation_tokens_nonempty]. Qed.
#[local] Hint Rewrite memory_value_list_literal memory_annotation_list_literal : memory_wire.
Theorem memory_certificate_parse_literal certificate rest :
 memory_read_certificate (memory_certificate_body_tokens certificate++rest)=Some(certificate,rest).
Proof.
 destruct certificate as [entry annotations coverage dimensions projection valueEntry rows valueRefs sites terms offsets upper ranks cap graph witness]; unfold memory_read_certificate,memory_certificate_body_tokens.
 cbn [memory_certificate_entry memory_certificate_annotations memory_certificate_coverage memory_certificate_dimensions
 memory_certificate_projection memory_certificate_value_rows memory_certificate_value_entry
 memory_certificate_value_coverage memory_certificate_sites memory_certificate_terms memory_certificate_offsets
 memory_certificate_upper memory_certificate_ranks memory_certificate_rank_cap memory_certificate_flow memory_certificate_lp].
 memory_wire_parse.
Qed.
Theorem memory_certificate_token_roundtrip certificate :
 memory_decode_certificate_tokens (memory_certificate_tokens certificate)=NumericInputDecoded certificate.
Proof.
 unfold memory_decode_certificate_tokens,memory_certificate_tokens; cbn [app Z.eqb andb].
 pose proof (memory_certificate_parse_literal certificate []) as H; rewrite app_nil_r in H.
 rewrite H; reflexivity.
Qed.

Theorem memory_certificate_consumes_all bytes packet :
  memory_decode_certificate bytes = NumericInputDecoded packet ->
  exists body, wire_integers (wire_words bytes []) = Some (57434343 :: 3 :: 3 :: body) /\
    memory_read_certificate body = Some (packet, []).
Proof.
  unfold memory_decode_certificate.
  destruct (wire_integers (wire_words bytes [])) as [tokens|] eqn:Htokens; [|discriminate].
  unfold memory_decode_certificate_tokens.
  destruct tokens as [|magic [|version [|profile body]]]; try discriminate.
  destruct (Z.eqb magic 57434343) eqn:Hmagic; [|discriminate].
  destruct (Z.eqb version 3 && Z.eqb profile 3) eqn:Hversion; [|discriminate].
  destruct (memory_read_certificate body) as [[value rest]|] eqn:Hbody; [|discriminate].
  destruct rest; [|discriminate]. intros H; inversion H; subst value.
  apply Z.eqb_eq in Hmagic; apply andb_true_iff in Hversion; destruct Hversion as [Hv Hp].
  apply Z.eqb_eq in Hv, Hp; subst magic version profile. exists body; auto.
Qed.

Theorem memory_certificate_version_incompatible body version profile :
  version <> 3 \/ profile <> 3 ->
  memory_decode_certificate_tokens (57434343 :: version :: profile :: body) = NumericInputUnsupported.
Proof.
  intro H; unfold memory_decode_certificate_tokens.
  assert (Z.eqb version 3 && Z.eqb profile 3 = false) as E.
  { apply Bool.not_true_is_false; rewrite andb_true_iff, !Z.eqb_eq; tauto. }
  cbn [Z.eqb Pos.eqb]; rewrite E; reflexivity.
Qed.


(* Typed independent input remains explicit; result classification and the
   independent-input byte decoder are not supplied by this adapter. *)
Definition memory_check_certificate_bytes input bytes : option Q :=
 match memory_decode_certificate bytes with
 | NumericInputDecoded certificate=>memory_check_finite input certificate
 | _=>None end.
Theorem memory_certificate_bytes_refines input bytes bound :
 memory_check_certificate_bytes input bytes=Some bound ->
 exists certificate,memory_decode_certificate bytes=NumericInputDecoded certificate /\
 memory_check_finite input certificate=Some bound.
Proof.
 unfold memory_check_certificate_bytes.
 destruct (memory_decode_certificate bytes) as [certificate| |] eqn:H; try discriminate.
 intro Ha; exists certificate; auto.
Qed.
