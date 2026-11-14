(* SPDX-License-Identifier: BSD-3-Clause
   Exact independent-input binding for CFG certificates. The -2 envelope marker
   distinguishes bound packets from the unbound development certificate body. *)
From Stdlib Require Import List String Bool ZArith QArith.
From WcetProof Require Import Wire NumericInputWire CollectingCertificateWire
 MemoryPipelineCertificateWire MemoryPipelineInputWire MemoryPipelineFinite.
Import ListNotations.
Local Open Scope Z_scope.
Record memory_bound_packet := MemoryBoundPacket {
 memory_packet_program : list Z;
 memory_packet_model : list Z;
 memory_packet_certificate : memory_finite_certificate
}.
Definition memory_read_packet : parser memory_bound_packet :=
 letp program:=collecting_read_list read_z in
 letp model:=collecting_read_list read_z in
 letp certificate:=memory_read_certificate in preturn(MemoryBoundPacket program model certificate).
Definition memory_packet_body_tokens packet :=
 collecting_list_tokens collecting_z_tokens (memory_packet_program packet)++
 collecting_list_tokens collecting_z_tokens (memory_packet_model packet)++
 memory_certificate_body_tokens (memory_packet_certificate packet).
Definition memory_packet_tokens packet := [57434343;3;3;-2]++memory_packet_body_tokens packet.
Definition memory_decode_packet_tokens tokens : numeric_input_result memory_bound_packet :=
 match tokens with magic::version::profile::binding::body=>
 if Z.eqb magic 57434343 then
 if Z.eqb version 3 && Z.eqb profile 3 && Z.eqb binding (-2) then
 match memory_read_packet body with Some(packet,[])=>NumericInputDecoded packet | _=>NumericInputInvalid end
 else NumericInputUnsupported else NumericInputInvalid
 | _=>NumericInputInvalid end.
Definition memory_decode_packet bytes :=
 match wire_integers (wire_words bytes []) with
 | Some tokens=>memory_decode_packet_tokens tokens | None=>NumericInputInvalid end.
Definition memory_packet_bound program_bytes model_bytes packet :=
 match wire_integers (wire_words program_bytes []),wire_integers (wire_words model_bytes []) with
 | Some p,Some m=>wire_integer_list_equal p (memory_packet_program packet) && wire_integer_list_equal m (memory_packet_model packet)
 | _,_=>false end.
Definition memory_check_bound_bytes program_bytes model_bytes certificate_bytes : option Q :=
 match memory_decode_inputs program_bytes model_bytes,memory_decode_packet certificate_bytes with
 | NumericInputDecoded input,NumericInputDecoded packet=>
 if memory_packet_bound program_bytes model_bytes packet then memory_check_finite input (memory_packet_certificate packet) else None
 | _,_=>None end.
Theorem memory_packet_parse_literal packet rest :
 memory_read_packet (memory_packet_body_tokens packet++rest)=Some(packet,rest).
Proof.
 destruct packet as [p m c]; unfold memory_read_packet,memory_packet_body_tokens;
 cbn [memory_packet_program memory_packet_model memory_packet_certificate].
 repeat rewrite <-app_assoc.
 unfold pbind at 1; rewrite collecting_read_z_list_literal.
 unfold pbind at 1; rewrite collecting_read_z_list_literal.
 unfold pbind at 1; rewrite memory_certificate_parse_literal; reflexivity.
Qed.
Theorem memory_packet_roundtrip packet : memory_decode_packet_tokens (memory_packet_tokens packet)=NumericInputDecoded packet.
Proof.
 unfold memory_decode_packet_tokens,memory_packet_tokens; cbn [app Z.eqb andb].
 pose proof (memory_packet_parse_literal packet []) as H; rewrite app_nil_r in H.
 rewrite H; reflexivity.
Qed.
Theorem memory_packet_bound_exact program_bytes model_bytes packet :
 memory_packet_bound program_bytes model_bytes packet=true ->
 wire_integers (wire_words program_bytes [])=Some(memory_packet_program packet) /\
 wire_integers (wire_words model_bytes [])=Some(memory_packet_model packet).
Proof.
 unfold memory_packet_bound.
 destruct (wire_integers (wire_words program_bytes [])) as [p|] eqn:Hp;
 destruct (wire_integers (wire_words model_bytes [])) as [m|] eqn:Hm; try discriminate.
 rewrite andb_true_iff,!wire_integer_list_equal_spec; intros [-> ->]; auto.
Qed.
Theorem memory_bound_bytes_refines program_bytes model_bytes certificate_bytes bound :
 memory_check_bound_bytes program_bytes model_bytes certificate_bytes=Some bound ->
 exists input packet,memory_decode_inputs program_bytes model_bytes=NumericInputDecoded input /\
 memory_decode_packet certificate_bytes=NumericInputDecoded packet /\
 memory_packet_bound program_bytes model_bytes packet=true /\
 memory_check_finite input (memory_packet_certificate packet)=Some bound.
Proof.
 unfold memory_check_bound_bytes.
 destruct (memory_decode_inputs program_bytes model_bytes) as [input| |] eqn:Hi;
 destruct (memory_decode_packet certificate_bytes) as [packet| |] eqn:Hp; try discriminate.
 destruct (memory_packet_bound program_bytes model_bytes packet) eqn:Hb; [|discriminate].
 intro Ha; exists input,packet; auto.
Qed.
Theorem memory_packet_consumes_all bytes packet :
 memory_decode_packet bytes=NumericInputDecoded packet ->
 exists body,wire_integers (wire_words bytes [])=Some(57434343::3::3::(-2)::body) /\
 memory_read_packet body=Some(packet,[]).
Proof.
 unfold memory_decode_packet.
 destruct (wire_integers (wire_words bytes [])) as [tokens|] eqn:Ht; [|discriminate].
 unfold memory_decode_packet_tokens.
 destruct tokens as [|magic [|version [|profile [|binding body]]]]; try discriminate.
 destruct (Z.eqb magic 57434343) eqn:Hm; [|discriminate].
 destruct (Z.eqb version 3 && Z.eqb profile 3 && Z.eqb binding (-2)) eqn:Hv; [|discriminate].
 destruct (memory_read_packet body) as [[value rest]|] eqn:Hp; [|discriminate].
 destruct rest; [|discriminate]. intro H; inversion H; subst value.
 apply Z.eqb_eq in Hm. rewrite !andb_true_iff,!Z.eqb_eq in Hv.
 destruct Hv as [[Hv Hprofile] Hb]; subst magic version profile binding. exists body; auto.
Qed.

Lemma memory_bound_bytes_checked program_bytes model_bytes certificate_bytes input bound :
 memory_decode_inputs program_bytes model_bytes=NumericInputDecoded input ->
 memory_check_bound_bytes program_bytes model_bytes certificate_bytes=Some bound ->
 exists certificate,memory_check_finite input certificate=Some bound.
Proof.
 intros Hd Ha. destruct (memory_bound_bytes_refines _ _ _ _ Ha) as [actual [packet [Hi [_ [_ Hcheck]]]]].
 rewrite Hd in Hi; inversion Hi; subst actual. eauto.
Qed.

From WcetProof Require Import LocalMachineProgram MachineInstructions CollectingFinite AssemblyOrderValues CfgFiniteCertificate WordMemoryFinite
 MemoryPipelineTiming MemoryPipelineService MemoryPipelineMaximal LocalRoundTiming.
Theorem memory_bound_bytes_maximal_bound input programBytes modelBytes certificateBytes bound file actualSigned actualUnsigned memory
 start departure labels events after finish :
 memory_decode_inputs programBytes modelBytes=NumericInputDecoded input ->
 memory_check_bound_bytes programBytes modelBytes certificateBytes=Some bound ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers (fst (memory_input_region input)))) file ->
 order_flag_gamma (cfg_value_signed (fst (memory_input_region input))) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (fst (memory_input_region input))) actualUnsigned ->
 finite_memory_gamma (snd (memory_input_region input)) memory ->
 local_pending_service (memory_emitted_pending (memory_finite_program input) (memory_finite_model input)
 (local_machine_delay (memory_input_parameters input)) (memory_finite_initial input file actualSigned actualUnsigned memory) start)
 departure (local_machine_delay (memory_input_parameters input)) ->
 memory_running_trace (memory_finite_program input) (memory_finite_model input)
 (local_machine_delay (memory_input_parameters input)) (memory_finite_initial input file actualSigned actualUnsigned memory)
 start labels events after finish ->
 memory_finite_maximal (memory_finite_program input) (memory_finite_model input)
 (local_machine_delay (memory_input_parameters input)) after finish ->
 memory_finished_at (memory_finite_program input) after /\ (finish-start<=bound)%Q.
Proof.
 intros Hinput Hcheck Hr Hs Hu Hm Hservice Htrace Hmaximal.
 destruct(memory_bound_bytes_checked _ _ _ _ _ Hinput Hcheck) as [certificate Haccepted].
 eapply memory_finite_maximal_bound; eassumption.
Qed.
Theorem memory_bound_bytes_no_infinite input programBytes modelBytes certificateBytes bound file actualSigned actualUnsigned memory states clocks labels events :
 memory_decode_inputs programBytes modelBytes=NumericInputDecoded input ->
 memory_check_bound_bytes programBytes modelBytes certificateBytes=Some bound ->
 states 0%nat=memory_finite_initial input file actualSigned actualUnsigned memory ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers (fst (memory_input_region input)))) file ->
 order_flag_gamma (cfg_value_signed (fst (memory_input_region input))) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (fst (memory_input_region input))) actualUnsigned ->
 finite_memory_gamma (snd (memory_input_region input)) memory ->
 ~(forall n,memory_running_update (memory_finite_program input) (memory_finite_model input)
 (local_machine_delay (memory_input_parameters input)) (states n) (clocks n) (labels n) (events n) (states (S n)) (clocks (S n))).
Proof.
 intros Hinput Hcheck Hstart Hr Hs Hu Hm Hrun.
 destruct(memory_bound_bytes_checked _ _ _ _ _ Hinput Hcheck) as [certificate Haccepted].
 eapply memory_finite_no_infinite; eassumption.
Qed.
