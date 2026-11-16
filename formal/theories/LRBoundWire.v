(* SPDX-License-Identifier: BSD-3-Clause
   LR format 3 profiles 4 (register/control) and 5 (aligned-word memory).
   Reuse evidence bodies; exact independent input tokens are bound in packets. *)
From Stdlib Require Import List String Bool ZArith QArith.
From WcetProof Require Import Wire NumericInputWire CollectingCertificateWire
 CfgBoundWire MemoryPipelineBoundWire CfgFiniteCertificate MemoryPipelineFinite
 CfgLRFinite LRInputWire.
Import ListNotations.
Local Open Scope Z_scope.

Definition cfg_lr_packet_tokens packet := [57434343;3;4;-2]++cfg_packet_body_tokens packet.
Definition cfg_lr_decode_packet_tokens tokens : numeric_input_result cfg_bound_packet :=
 match tokens with magic::version::profile::binding::body=>
 if Z.eqb magic 57434343 then
 if Z.eqb version 3 && Z.eqb profile 4 && Z.eqb binding (-2) then
 match cfg_read_packet body with Some(packet,[])=>NumericInputDecoded packet | _=>NumericInputInvalid end
 else NumericInputUnsupported else NumericInputInvalid
 | _=>NumericInputInvalid end.
Definition cfg_lr_decode_packet bytes :=
 match wire_integers(wire_words bytes []) with
 |Some tokens=>cfg_lr_decode_packet_tokens tokens |None=>NumericInputInvalid end.
Definition cfg_lr_check_bound_bytes program_bytes model_bytes certificate_bytes : option Q :=
 match cfg_lr_decode_inputs program_bytes model_bytes,cfg_lr_decode_packet certificate_bytes with
 |NumericInputDecoded(input,(theta,rho)),NumericInputDecoded packet=>
 if cfg_packet_bound program_bytes model_bytes packet then
 cfg_lr_check_finite input theta rho (cfg_packet_certificate packet) else None
 |_,_=>None end.
Theorem cfg_lr_packet_roundtrip packet :
 cfg_lr_decode_packet_tokens (cfg_lr_packet_tokens packet)=NumericInputDecoded packet.
Proof.
 unfold cfg_lr_decode_packet_tokens,cfg_lr_packet_tokens; cbn [app Z.eqb andb].
 pose proof (cfg_packet_parse_literal packet []) as H; rewrite app_nil_r in H; rewrite H; reflexivity.
Qed.
Theorem cfg_lr_bound_bytes_refines program_bytes model_bytes certificate_bytes bound :
 cfg_lr_check_bound_bytes program_bytes model_bytes certificate_bytes=Some bound ->
 exists input theta rho packet,
 cfg_lr_decode_inputs program_bytes model_bytes=NumericInputDecoded(input,(theta,rho)) /\
 cfg_lr_decode_packet certificate_bytes=NumericInputDecoded packet /\
 wire_integers(wire_words program_bytes [])=Some(cfg_packet_program packet) /\
 wire_integers(wire_words model_bytes [])=Some(cfg_packet_model packet) /\
 cfg_lr_check_finite input theta rho (cfg_packet_certificate packet)=Some bound.
Proof.
 unfold cfg_lr_check_bound_bytes.
 destruct (cfg_lr_decode_inputs program_bytes model_bytes) as [[input [theta rho]]| |] eqn:Hi;
 destruct (cfg_lr_decode_packet certificate_bytes) as [packet| |] eqn:Hp; try discriminate.
 destruct (cfg_packet_bound program_bytes model_bytes packet) eqn:Hb; [|discriminate].
 intro Hcheck; destruct (cfg_packet_bound_exact _ _ _ Hb) as [Hprogram Hmodel].
 exists input,theta,rho,packet; repeat split; assumption.
Qed.
Theorem cfg_lr_packet_consumes_all bytes packet :
 cfg_lr_decode_packet bytes=NumericInputDecoded packet ->
 exists body,wire_integers(wire_words bytes [])=Some(57434343::3::4::(-2)::body) /\
 cfg_read_packet body=Some(packet,[]).
Proof.
 unfold cfg_lr_decode_packet.
 destruct (wire_integers(wire_words bytes [])) as [tokens|] eqn:Ht; [|discriminate].
 unfold cfg_lr_decode_packet_tokens.
 destruct tokens as [|magic [|version [|profile [|binding body]]]]; try discriminate.
 destruct (Z.eqb magic 57434343) eqn:Hm; [|discriminate].
 destruct (Z.eqb version 3 && Z.eqb profile 4 && Z.eqb binding (-2)) eqn:Hv; [|discriminate].
 destruct (cfg_read_packet body) as [[value rest]|] eqn:Hp; [|discriminate].
 destruct rest; [|discriminate]. intro H; inversion H; subst value.
 apply Z.eqb_eq in Hm. rewrite !andb_true_iff,!Z.eqb_eq in Hv.
 destruct Hv as [[Hv Hprofile] Hb]; subst magic version profile binding; exists body; auto.
Qed.
Theorem cfg_lr_packet_profile_incompatible body version profile :
 version<>3 \/ profile<>4 ->
 cfg_lr_decode_packet_tokens (57434343::version::profile::(-2)::body)=NumericInputUnsupported.
Proof.
 intro Hbad; unfold cfg_lr_decode_packet_tokens; cbn [Z.eqb].
 destruct (Z.eqb version 3) eqn:Hv; [|reflexivity].
 destruct (Z.eqb profile 4) eqn:Hp; [|reflexivity].
 apply Z.eqb_eq in Hv,Hp; exfalso; tauto.
Qed.

Definition memory_lr_packet_tokens packet := [57434343;3;5;-2]++memory_packet_body_tokens packet.
Definition memory_lr_decode_packet_tokens tokens : numeric_input_result memory_bound_packet :=
 match tokens with magic::version::profile::binding::body=>
 if Z.eqb magic 57434343 then
 if Z.eqb version 3 && Z.eqb profile 5 && Z.eqb binding (-2) then
 match memory_read_packet body with Some(packet,[])=>NumericInputDecoded packet | _=>NumericInputInvalid end
 else NumericInputUnsupported else NumericInputInvalid
 | _=>NumericInputInvalid end.
Definition memory_lr_decode_packet bytes :=
 match wire_integers(wire_words bytes []) with
 |Some tokens=>memory_lr_decode_packet_tokens tokens |None=>NumericInputInvalid end.
Definition memory_lr_check_bound_bytes program_bytes model_bytes certificate_bytes : option Q :=
 match memory_lr_decode_inputs program_bytes model_bytes,memory_lr_decode_packet certificate_bytes with
 |NumericInputDecoded(input,(theta,rho)),NumericInputDecoded packet=>
 if memory_packet_bound program_bytes model_bytes packet then
 memory_lr_check_finite input theta rho (memory_packet_certificate packet) else None
 |_,_=>None end.
Theorem memory_lr_packet_roundtrip packet :
 memory_lr_decode_packet_tokens (memory_lr_packet_tokens packet)=NumericInputDecoded packet.
Proof.
 unfold memory_lr_decode_packet_tokens,memory_lr_packet_tokens; cbn [app Z.eqb andb].
 pose proof (memory_packet_parse_literal packet []) as H; rewrite app_nil_r in H; rewrite H; reflexivity.
Qed.
Theorem memory_lr_bound_bytes_refines program_bytes model_bytes certificate_bytes bound :
 memory_lr_check_bound_bytes program_bytes model_bytes certificate_bytes=Some bound ->
 exists input theta rho packet,
 memory_lr_decode_inputs program_bytes model_bytes=NumericInputDecoded(input,(theta,rho)) /\
 memory_lr_decode_packet certificate_bytes=NumericInputDecoded packet /\
 wire_integers(wire_words program_bytes [])=Some(memory_packet_program packet) /\
 wire_integers(wire_words model_bytes [])=Some(memory_packet_model packet) /\
 memory_lr_check_finite input theta rho (memory_packet_certificate packet)=Some bound.
Proof.
 unfold memory_lr_check_bound_bytes.
 destruct (memory_lr_decode_inputs program_bytes model_bytes) as [[input [theta rho]]| |] eqn:Hi;
 destruct (memory_lr_decode_packet certificate_bytes) as [packet| |] eqn:Hp; try discriminate.
 destruct (memory_packet_bound program_bytes model_bytes packet) eqn:Hb; [|discriminate].
 intro Hcheck; destruct (memory_packet_bound_exact _ _ _ Hb) as [Hprogram Hmodel].
 exists input,theta,rho,packet; repeat split; assumption.
Qed.
Theorem memory_lr_packet_consumes_all bytes packet :
 memory_lr_decode_packet bytes=NumericInputDecoded packet ->
 exists body,wire_integers(wire_words bytes [])=Some(57434343::3::5::(-2)::body) /\
 memory_read_packet body=Some(packet,[]).
Proof.
 unfold memory_lr_decode_packet.
 destruct (wire_integers(wire_words bytes [])) as [tokens|] eqn:Ht; [|discriminate].
 unfold memory_lr_decode_packet_tokens.
 destruct tokens as [|magic [|version [|profile [|binding body]]]]; try discriminate.
 destruct (Z.eqb magic 57434343) eqn:Hm; [|discriminate].
 destruct (Z.eqb version 3 && Z.eqb profile 5 && Z.eqb binding (-2)) eqn:Hv; [|discriminate].
 destruct (memory_read_packet body) as [[value rest]|] eqn:Hp; [|discriminate].
 destruct rest; [|discriminate]. intro H; inversion H; subst value.
 apply Z.eqb_eq in Hm. rewrite !andb_true_iff,!Z.eqb_eq in Hv.
 destruct Hv as [[Hv Hprofile] Hb]; subst magic version profile binding; exists body; auto.
Qed.
Theorem memory_lr_packet_profile_incompatible body version profile :
 version<>3 \/ profile<>5 ->
 memory_lr_decode_packet_tokens (57434343::version::profile::(-2)::body)=NumericInputUnsupported.
Proof.
 intro Hbad; unfold memory_lr_decode_packet_tokens; cbn [Z.eqb].
 destruct (Z.eqb version 3) eqn:Hv; [|reflexivity].
 destruct (Z.eqb profile 5) eqn:Hp; [|reflexivity].
 apply Z.eqb_eq in Hv,Hp; exfalso; tauto.
Qed.
