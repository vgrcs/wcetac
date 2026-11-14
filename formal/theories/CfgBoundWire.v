(* SPDX-License-Identifier: BSD-3-Clause
   Exact independent-input binding for CFG certificates. The -2 envelope marker
   distinguishes bound packets from the unbound development certificate body. *)
From Stdlib Require Import List String Bool ZArith QArith.
From WcetProof Require Import Wire NumericInputWire CollectingCertificateWire
 CfgCertificateWire CfgInputWire CfgFiniteCertificate.
Import ListNotations.
Local Open Scope Z_scope.
Record cfg_bound_packet := CfgBoundPacket {
 cfg_packet_program : list Z;
 cfg_packet_model : list Z;
 cfg_packet_certificate : cfg_finite_certificate
}.
Definition cfg_read_packet : parser cfg_bound_packet :=
 letp program:=collecting_read_list read_z in
 letp model:=collecting_read_list read_z in
 letp certificate:=cfg_read_certificate in preturn(CfgBoundPacket program model certificate).
Definition cfg_packet_body_tokens packet :=
 collecting_list_tokens collecting_z_tokens (cfg_packet_program packet)++
 collecting_list_tokens collecting_z_tokens (cfg_packet_model packet)++
 cfg_certificate_body_tokens (cfg_packet_certificate packet).
Definition cfg_packet_tokens packet := [57434343;3;2;-2]++cfg_packet_body_tokens packet.
Definition cfg_decode_packet_tokens tokens : numeric_input_result cfg_bound_packet :=
 match tokens with magic::version::profile::binding::body=>
 if Z.eqb magic 57434343 then
 if Z.eqb version 3 && Z.eqb profile 2 && Z.eqb binding (-2) then
 match cfg_read_packet body with Some(packet,[])=>NumericInputDecoded packet | _=>NumericInputInvalid end
 else NumericInputUnsupported else NumericInputInvalid
 | _=>NumericInputInvalid end.
Definition cfg_decode_packet bytes :=
 match wire_integers (wire_words bytes []) with
 | Some tokens=>cfg_decode_packet_tokens tokens | None=>NumericInputInvalid end.
Definition cfg_packet_bound program_bytes model_bytes packet :=
 match wire_integers (wire_words program_bytes []),wire_integers (wire_words model_bytes []) with
 | Some p,Some m=>wire_integer_list_equal p (cfg_packet_program packet) && wire_integer_list_equal m (cfg_packet_model packet)
 | _,_=>false end.
Definition cfg_check_bound_bytes program_bytes model_bytes certificate_bytes : option Q :=
 match cfg_decode_inputs program_bytes model_bytes,cfg_decode_packet certificate_bytes with
 | NumericInputDecoded input,NumericInputDecoded packet=>
 if cfg_packet_bound program_bytes model_bytes packet then cfg_check_finite input (cfg_packet_certificate packet) else None
 | _,_=>None end.
Theorem cfg_packet_parse_literal packet rest :
 cfg_read_packet (cfg_packet_body_tokens packet++rest)=Some(packet,rest).
Proof.
 destruct packet as [p m c]; unfold cfg_read_packet,cfg_packet_body_tokens;
 cbn [cfg_packet_program cfg_packet_model cfg_packet_certificate].
 repeat rewrite <-app_assoc.
 unfold pbind at 1; rewrite collecting_read_z_list_literal.
 unfold pbind at 1; rewrite collecting_read_z_list_literal.
 unfold pbind at 1; rewrite cfg_certificate_parse_literal; reflexivity.
Qed.
Theorem cfg_packet_roundtrip packet : cfg_decode_packet_tokens (cfg_packet_tokens packet)=NumericInputDecoded packet.
Proof.
 unfold cfg_decode_packet_tokens,cfg_packet_tokens; cbn [app Z.eqb andb].
 pose proof (cfg_packet_parse_literal packet []) as H; rewrite app_nil_r in H.
 rewrite H; reflexivity.
Qed.
Theorem cfg_packet_bound_exact program_bytes model_bytes packet :
 cfg_packet_bound program_bytes model_bytes packet=true ->
 wire_integers (wire_words program_bytes [])=Some(cfg_packet_program packet) /\
 wire_integers (wire_words model_bytes [])=Some(cfg_packet_model packet).
Proof.
 unfold cfg_packet_bound.
 destruct (wire_integers (wire_words program_bytes [])) as [p|] eqn:Hp;
 destruct (wire_integers (wire_words model_bytes [])) as [m|] eqn:Hm; try discriminate.
 rewrite andb_true_iff,!wire_integer_list_equal_spec; intros [-> ->]; auto.
Qed.
Theorem cfg_bound_bytes_refines program_bytes model_bytes certificate_bytes bound :
 cfg_check_bound_bytes program_bytes model_bytes certificate_bytes=Some bound ->
 exists input packet,cfg_decode_inputs program_bytes model_bytes=NumericInputDecoded input /\
 cfg_decode_packet certificate_bytes=NumericInputDecoded packet /\
 cfg_packet_bound program_bytes model_bytes packet=true /\
 cfg_check_finite input (cfg_packet_certificate packet)=Some bound.
Proof.
 unfold cfg_check_bound_bytes.
 destruct (cfg_decode_inputs program_bytes model_bytes) as [input| |] eqn:Hi;
 destruct (cfg_decode_packet certificate_bytes) as [packet| |] eqn:Hp; try discriminate.
 destruct (cfg_packet_bound program_bytes model_bytes packet) eqn:Hb; [|discriminate].
 intro Ha; exists input,packet; auto.
Qed.
Theorem cfg_packet_consumes_all bytes packet :
 cfg_decode_packet bytes=NumericInputDecoded packet ->
 exists body,wire_integers (wire_words bytes [])=Some(57434343::3::2::(-2)::body) /\
 cfg_read_packet body=Some(packet,[]).
Proof.
 unfold cfg_decode_packet.
 destruct (wire_integers (wire_words bytes [])) as [tokens|] eqn:Ht; [|discriminate].
 unfold cfg_decode_packet_tokens.
 destruct tokens as [|magic [|version [|profile [|binding body]]]]; try discriminate.
 destruct (Z.eqb magic 57434343) eqn:Hm; [|discriminate].
 destruct (Z.eqb version 3 && Z.eqb profile 2 && Z.eqb binding (-2)) eqn:Hv; [|discriminate].
 destruct (cfg_read_packet body) as [[value rest]|] eqn:Hp; [|discriminate].
 destruct rest; [|discriminate]. intro H; inversion H; subst value.
 apply Z.eqb_eq in Hm. rewrite !andb_true_iff,!Z.eqb_eq in Hv.
 destruct Hv as [[Hv Hprofile] Hb]; subst magic version profile binding. exists body; auto.
Qed.

Lemma cfg_bound_bytes_checked program_bytes model_bytes certificate_bytes input bound :
 cfg_decode_inputs program_bytes model_bytes=NumericInputDecoded input ->
 cfg_check_bound_bytes program_bytes model_bytes certificate_bytes=Some bound ->
 exists certificate,cfg_check_finite input certificate=Some bound.
Proof.
 intros Hd Ha. destruct (cfg_bound_bytes_refines _ _ _ _ Ha) as [actual [packet [Hi [_ [_ Hcheck]]]]].
 rewrite Hd in Hi; inversion Hi; subst actual. eauto.
Qed.
From WcetProof Require Import LocalMachineProgram MachineInstructions CfgLocalTiming CfgServiceRealization CfgMaximalExecution LocalRoundTiming AssemblyOrderValues AssemblyOrderImage CollectingFinite.
Theorem cfg_bound_bytes_maximal_bound input program_bytes model_bytes bytes bound file actualSigned actualUnsigned
 start departure labels events after finish :
 cfg_decode_inputs program_bytes model_bytes=NumericInputDecoded input ->
 cfg_check_bound_bytes program_bytes model_bytes bytes=Some bound ->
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
 intros Hd Ha. destruct (cfg_bound_bytes_checked _ _ _ _ _ Hd Ha) as [certificate Hchecked].
 eapply cfg_finite_maximal_bound; exact Hchecked.
Qed.
Theorem cfg_bound_bytes_no_infinite input program_bytes model_bytes bytes bound file actualSigned actualUnsigned states clocks labels events departure :
 cfg_decode_inputs program_bytes model_bytes=NumericInputDecoded input ->
 cfg_check_bound_bytes program_bytes model_bytes bytes=Some bound ->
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
 intros Hd Ha. destruct (cfg_bound_bytes_checked _ _ _ _ _ Hd Ha) as [certificate Hchecked].
 eapply cfg_finite_no_infinite; exact Hchecked.
Qed.
