(* SPDX-License-Identifier: BSD-3-Clause
   CFG certificate format 3/profile 2. Decoding alone authorizes no WCET claim.
   Independent program/model decoding and binding are separate obligations. *)
From Stdlib Require Import List String Bool ZArith QArith Lia.
From WcetProof Require Import Wire NumericInputWire CollectingCertificateWire
 RegisterIdentity Word32 CollectingFinite CfgFiniteCertificate.
Import ListNotations.
Local Open Scope Z_scope.
Definition cfg_read_bool : parser bool :=
 letp x:=read_z in fun rest=>match x with 0=>Some(false,rest) | 1=>Some(true,rest) | _=>None end.
Definition cfg_bool_tokens (b:bool) : list Z := if b then [1] else [0].
Definition cfg_read_flag : parser (option bool) :=
 letp x:=read_z in fun rest=>match x with -1=>Some(None,rest) | 0=>Some(Some false,rest) | 1=>Some(Some true,rest) | _=>None end.
Definition cfg_flag_tokens (b:option bool) : list Z := match b with None=>[-1] | Some b=>cfg_bool_tokens b end.
Definition cfg_read_zpair : parser (Z*Z) :=
 letp a:=read_z in letp b:=read_z in preturn (a,b).
Definition cfg_zpair_tokens (p:Z*Z) := [fst p;snd p].
Definition cfg_read_term : parser (register_name*Z) :=
 letp r:=numeric_read_register in letp c:=read_z in preturn (r,c).
Definition cfg_term_tokens (p:register_name*Z) := [numeric_register_token (fst p);snd p].
Definition cfg_read_value : parser cfg_finite_value :=
 letp pc:=read_z in letp regs:=collecting_read_list collecting_read_interval in
 letp zero:=cfg_read_bool in letp signed:=cfg_read_flag in letp unsigned:=cfg_read_flag in
 preturn (CfgFiniteValue pc regs zero signed unsigned).
Definition cfg_value_tokens v := [cfg_value_pc v] ++
 collecting_list_tokens collecting_interval_tokens (cfg_value_registers v) ++
 cfg_bool_tokens (cfg_value_zero v) ++ cfg_flag_tokens (cfg_value_signed v) ++ cfg_flag_tokens (cfg_value_unsigned v).
Definition cfg_read_annotation : parser (cfg_finite_value*collecting_finite_core) :=
 letp value:=cfg_read_value in letp core:=collecting_read_core in preturn (value,core).
Definition cfg_annotation_tokens a := cfg_value_tokens (fst a) ++ collecting_core_tokens (snd a).
Definition cfg_read_certificate : parser cfg_finite_certificate :=
 letp entry:=read_nat in
 letp annotations:=collecting_read_list cfg_read_annotation in
 letp coverage:=collecting_read_list (collecting_read_list collecting_read_option_nat) in
 letp dimensions:=collecting_read_list (collecting_read_list read_nat) in
 letp projection:=collecting_read_list read_nat in
 letp value_initial:=cfg_read_value in
 letp value_rows:=collecting_read_list cfg_read_value in
 letp value_entry:=read_nat in
 letp value_coverage:=collecting_read_list (collecting_read_list collecting_read_option_nat) in
 letp sites:=collecting_read_list read_z in
 letp terms:=collecting_read_list cfg_read_term in
 letp offsets:=collecting_read_list cfg_read_zpair in
 letp upper:=read_z in
 letp ranks:=collecting_read_list cfg_read_zpair in
 letp rank_cap:=read_z in
 letp flow:=collecting_read_flow_graph in
 letp lp:=collecting_read_flow_witness in
 preturn (CfgFiniteCertificate entry annotations coverage dimensions projection value_initial value_rows value_entry value_coverage sites terms offsets upper ranks rank_cap flow lp).
Definition cfg_certificate_body_tokens c :=
 (collecting_nat_tokens) (cfg_certificate_entry c) ++
 (collecting_list_tokens cfg_annotation_tokens) (cfg_certificate_annotations c) ++
 (collecting_list_tokens (collecting_list_tokens collecting_option_nat_tokens)) (cfg_certificate_coverage c) ++
 (collecting_list_tokens (collecting_list_tokens collecting_nat_tokens)) (cfg_certificate_dimensions c) ++
 (collecting_list_tokens collecting_nat_tokens) (cfg_certificate_projection c) ++
 (cfg_value_tokens) (cfg_certificate_value_initial c) ++
 (collecting_list_tokens cfg_value_tokens) (cfg_certificate_value_rows c) ++
 (collecting_nat_tokens) (cfg_certificate_value_entry c) ++
 (collecting_list_tokens (collecting_list_tokens collecting_option_nat_tokens)) (cfg_certificate_value_coverage c) ++
 (collecting_list_tokens collecting_z_tokens) (cfg_certificate_sites c) ++
 (collecting_list_tokens cfg_term_tokens) (cfg_certificate_terms c) ++
 (collecting_list_tokens cfg_zpair_tokens) (cfg_certificate_offsets c) ++
 (collecting_z_tokens) (cfg_certificate_upper c) ++
 (collecting_list_tokens cfg_zpair_tokens) (cfg_certificate_ranks c) ++
 (collecting_z_tokens) (cfg_certificate_rank_cap c) ++
 (collecting_flow_graph_tokens) (cfg_certificate_flow c) ++
 (collecting_flow_witness_tokens) (cfg_certificate_lp c).
Definition cfg_certificate_tokens c := [57434343;3;2] ++ cfg_certificate_body_tokens c.
Definition cfg_decode_certificate_tokens input : numeric_input_result cfg_finite_certificate :=
 match input with
 | magic::version::profile::body=>
 if Z.eqb magic 57434343 then
 if Z.eqb version 3 && Z.eqb profile 2 then
 match cfg_read_certificate body with
 | Some(c,[])=>NumericInputDecoded c | _=>NumericInputInvalid end
 else NumericInputUnsupported else NumericInputInvalid
 | _=>NumericInputInvalid end.
Definition cfg_decode_certificate (bytes:string) :=
 match wire_integers (wire_words bytes []) with
 | Some tokens=>cfg_decode_certificate_tokens tokens | None=>NumericInputInvalid end.

Lemma cfg_bool_literal b rest : cfg_read_bool (cfg_bool_tokens b++rest)=Some(b,rest).
Proof. destruct b; reflexivity. Qed.
Lemma cfg_flag_literal b rest : cfg_read_flag (cfg_flag_tokens b++rest)=Some(b,rest).
Proof. destruct b as [[|]|]; reflexivity. Qed.
Lemma cfg_zpair_literal p rest : cfg_read_zpair (cfg_zpair_tokens p++rest)=Some(p,rest).
Proof. destruct p; reflexivity. Qed.
Lemma cfg_term_literal p rest : cfg_read_term (cfg_term_tokens p++rest)=Some(p,rest).
Proof.
 destruct p as [r c]; unfold cfg_read_term,cfg_term_tokens; cbn [fst snd app].
 unfold pbind at 1. rewrite numeric_register_parse_literal. reflexivity.
Qed.
#[local] Hint Rewrite cfg_bool_literal cfg_flag_literal cfg_zpair_literal cfg_term_literal
 collecting_read_z_literal collecting_read_nat_literal collecting_read_nat_cons_literal
 collecting_read_interval_list_literal collecting_read_core_literal collecting_read_flow_graph_literal
 collecting_read_flow_witness_literal collecting_read_nat_list_literal collecting_read_z_list_literal : cfg_wire.
Ltac cfg_wire_parse :=
 repeat rewrite <- app_assoc;
 repeat (progress (unfold pbind at 1; autorewrite with cfg_wire; cbn [preturn app read_z])); reflexivity.
Lemma cfg_value_literal value rest : cfg_read_value (cfg_value_tokens value++rest)=Some(value,rest).
Proof.
 destruct value as [pc regs zero signed unsigned]; unfold cfg_read_value,cfg_value_tokens;
 cbn [cfg_value_pc cfg_value_registers cfg_value_zero cfg_value_signed cfg_value_unsigned].
 cfg_wire_parse.
Qed.
#[local] Hint Rewrite cfg_value_literal : cfg_wire.
Lemma cfg_annotation_literal value rest : cfg_read_annotation (cfg_annotation_tokens value++rest)=Some(value,rest).
Proof. destruct value; unfold cfg_read_annotation,cfg_annotation_tokens; cbn [fst snd]; cfg_wire_parse. Qed.
Lemma cfg_value_tokens_nonempty value : (1<=List.length (cfg_value_tokens value))%nat.
Proof. unfold cfg_value_tokens; simpl; lia. Qed.
Lemma cfg_annotation_tokens_nonempty value : (1<=List.length (cfg_annotation_tokens value))%nat.
Proof. unfold cfg_annotation_tokens; rewrite length_app; pose proof (cfg_value_tokens_nonempty (fst value)); lia. Qed.
Lemma cfg_value_list_literal values rest :
 collecting_read_list cfg_read_value (collecting_list_tokens cfg_value_tokens values++rest)=Some(values,rest).
Proof. apply collecting_read_list_literal; [apply cfg_value_literal|apply cfg_value_tokens_nonempty]. Qed.
Lemma cfg_annotation_list_literal values rest :
 collecting_read_list cfg_read_annotation (collecting_list_tokens cfg_annotation_tokens values++rest)=Some(values,rest).
Proof. apply collecting_read_list_literal; [apply cfg_annotation_literal|apply cfg_annotation_tokens_nonempty]. Qed.
Lemma cfg_term_list_literal values rest :
 collecting_read_list cfg_read_term (collecting_list_tokens cfg_term_tokens values++rest)=Some(values,rest).
Proof. apply collecting_read_list_literal; [apply cfg_term_literal|intro; simpl; lia]. Qed.
Lemma cfg_zpair_list_literal values rest :
 collecting_read_list cfg_read_zpair (collecting_list_tokens cfg_zpair_tokens values++rest)=Some(values,rest).
Proof. apply collecting_read_list_literal; [apply cfg_zpair_literal|intro; simpl; lia]. Qed.
Lemma cfg_nat_rows_literal values rest :
 collecting_read_list (collecting_read_list read_nat)
 (collecting_list_tokens (collecting_list_tokens collecting_nat_tokens) values++rest)=Some(values,rest).
Proof. apply collecting_read_list_literal; [apply collecting_read_nat_list_literal|intro; unfold collecting_list_tokens; simpl; lia]. Qed.
Lemma cfg_ref_rows_literal values rest :
 collecting_read_list (collecting_read_list collecting_read_option_nat)
 (collecting_list_tokens (collecting_list_tokens collecting_option_nat_tokens) values++rest)=Some(values,rest).
Proof. apply collecting_read_list_literal; [apply collecting_read_option_nat_list_literal|intro; unfold collecting_list_tokens; simpl; lia]. Qed.
#[local] Hint Rewrite cfg_value_list_literal cfg_annotation_list_literal cfg_term_list_literal
 cfg_zpair_list_literal cfg_nat_rows_literal cfg_ref_rows_literal : cfg_wire.
Theorem cfg_certificate_parse_literal certificate rest :
 cfg_read_certificate (cfg_certificate_body_tokens certificate++rest)=Some(certificate,rest).
Proof.
 destruct certificate as [entry annotations coverage dimensions projection initial rows valueEntry valueRefs sites terms offsets upper ranks cap graph witness]; unfold cfg_read_certificate,cfg_certificate_body_tokens.
 cbn [cfg_certificate_entry cfg_certificate_annotations cfg_certificate_coverage cfg_certificate_dimensions
 cfg_certificate_projection cfg_certificate_value_initial cfg_certificate_value_rows cfg_certificate_value_entry
 cfg_certificate_value_coverage cfg_certificate_sites cfg_certificate_terms cfg_certificate_offsets
 cfg_certificate_upper cfg_certificate_ranks cfg_certificate_rank_cap cfg_certificate_flow cfg_certificate_lp].
 cfg_wire_parse.
Qed.
Theorem cfg_certificate_token_roundtrip certificate :
 cfg_decode_certificate_tokens (cfg_certificate_tokens certificate)=NumericInputDecoded certificate.
Proof.
 unfold cfg_decode_certificate_tokens,cfg_certificate_tokens; cbn [app Z.eqb andb].
 pose proof (cfg_certificate_parse_literal certificate []) as H; rewrite app_nil_r in H.
 rewrite H; reflexivity.
Qed.

Theorem cfg_certificate_consumes_all bytes packet :
  cfg_decode_certificate bytes = NumericInputDecoded packet ->
  exists body, wire_integers (wire_words bytes []) = Some (57434343 :: 3 :: 2 :: body) /\
    cfg_read_certificate body = Some (packet, []).
Proof.
  unfold cfg_decode_certificate.
  destruct (wire_integers (wire_words bytes [])) as [tokens|] eqn:Htokens; [|discriminate].
  unfold cfg_decode_certificate_tokens.
  destruct tokens as [|magic [|version [|profile body]]]; try discriminate.
  destruct (Z.eqb magic 57434343) eqn:Hmagic; [|discriminate].
  destruct (Z.eqb version 3 && Z.eqb profile 2) eqn:Hversion; [|discriminate].
  destruct (cfg_read_certificate body) as [[value rest]|] eqn:Hbody; [|discriminate].
  destruct rest; [|discriminate]. intros H; inversion H; subst value.
  apply Z.eqb_eq in Hmagic; apply andb_true_iff in Hversion; destruct Hversion as [Hv Hp].
  apply Z.eqb_eq in Hv, Hp; subst magic version profile. exists body; auto.
Qed.

Theorem cfg_certificate_version_incompatible body version profile :
  version <> 3 \/ profile <> 2 ->
  cfg_decode_certificate_tokens (57434343 :: version :: profile :: body) = NumericInputUnsupported.
Proof.
  intro H; unfold cfg_decode_certificate_tokens.
  assert (Z.eqb version 3 && Z.eqb profile 2 = false) as E.
  { apply Bool.not_true_is_false; rewrite andb_true_iff, !Z.eqb_eq; tauto. }
  cbn [Z.eqb Pos.eqb]; rewrite E; reflexivity.
Qed.


(* Typed independent input remains explicit; result classification and the
   independent-input byte decoder are not supplied by this adapter. *)
Definition cfg_check_certificate_bytes input bytes : option Q :=
 match cfg_decode_certificate bytes with
 | NumericInputDecoded certificate=>cfg_check_finite input certificate
 | _=>None end.
Theorem cfg_certificate_bytes_refines input bytes bound :
 cfg_check_certificate_bytes input bytes=Some bound ->
 exists certificate,cfg_decode_certificate bytes=NumericInputDecoded certificate /\
 cfg_check_finite input certificate=Some bound.
Proof.
 unfold cfg_check_certificate_bytes.
 destruct (cfg_decode_certificate bytes) as [certificate| |] eqn:H; try discriminate.
 intro Ha; exists certificate; auto.
Qed.

From WcetProof Require Import LocalMachineProgram MachineInstructions CfgLocalTiming CfgServiceRealization CfgMaximalExecution LocalRoundTiming AssemblyOrderValues AssemblyOrderImage.
Theorem cfg_certificate_bytes_maximal_bound input bytes bound file actualSigned actualUnsigned
 start departure labels events after finish :
 cfg_check_certificate_bytes input bytes=Some bound ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers (cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed (cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (cfg_input_region input)) actualUnsigned ->
 local_pending_service (cfg_emitted_pending (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (cfg_finite_initial input file actualSigned actualUnsigned) start)
 departure (local_machine_delay (cfg_input_parameters input)) ->
 cfg_running_trace (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (cfg_finite_initial input file actualSigned actualUnsigned)
 start labels events after finish ->
 cfg_finite_maximal (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) after finish ->
 cfg_finished_at (order_code_image (cfg_input_code input)) (cfg_input_exit input) after /\ (finish-start<=bound)%Q.
Proof.
 intro H. destruct (cfg_certificate_bytes_refines _ _ _ H) as [certificate [_ Ha]].
 eapply cfg_finite_maximal_bound; exact Ha.
Qed.
Theorem cfg_certificate_bytes_no_infinite input bytes bound file actualSigned actualUnsigned states clocks labels events departure :
 cfg_check_certificate_bytes input bytes=Some bound ->
 states 0%nat=cfg_finite_initial input file actualSigned actualUnsigned ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers (cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed (cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (cfg_input_region input)) actualUnsigned ->
 local_pending_service (cfg_emitted_pending (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (states 0%nat) (clocks 0%nat))
 departure (local_machine_delay (cfg_input_parameters input)) ->
 ~(forall n,cfg_running_update (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (states n) (clocks n) (labels n) (events n) (states (S n)) (clocks (S n))).
Proof.
 intro H. destruct (cfg_certificate_bytes_refines _ _ _ H) as [certificate [_ Ha]].
 eapply cfg_finite_no_infinite; exact Ha.
Qed.
