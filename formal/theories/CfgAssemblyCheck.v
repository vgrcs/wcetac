(* SPDX-License-Identifier: BSD-3-Clause
   The kernel loads independent assembly source before checking evidence.
   Identity is the verified loaded image plus the exact independent model. *)
From Stdlib Require Import List String Bool ZArith QArith.
From WcetProof Require Import Wire NumericInputWire CollectingBudget CfgBudget
 CfgComponentResult CfgFiniteCertificate CfgInputWire CfgBoundWire CfgDiagnostic
 CfgAssemblyInput CfgLRFinite LRInputWire LRBoundWire LRDiagnostic.
Import ListNotations.
Definition cfg_source_packet_bound input model packet :=
 match wire_integers(wire_words model [])with
 |Some tokens=>wire_integer_list_equal
 (cfg_program_tokens(cfg_input_exit input)(cfg_input_code input))(cfg_packet_program packet) &&
 wire_integer_list_equal tokens(cfg_packet_model packet)
 |None=>false end.
Definition cfg_source_diagnostic_bytes limits source model certificate :=
 if collecting_documents_within limits source model certificate then
 match cfg_source_decode_inputs source model,cfg_decode_packet certificate with
 |NumericInputInvalid,_|_,NumericInputInvalid=>CfgInvalidEvidence CfgEncoding
 |NumericInputUnsupported,_|_,NumericInputUnsupported=>CfgUnknown CfgInput
 |NumericInputDecoded input,NumericInputDecoded packet=>
 if cfg_work_within limits(cfg_packet_certificate packet)then
 if cfg_source_packet_bound input model packet then
 cfg_diagnostic_finite input(cfg_packet_certificate packet)
 else CfgInvalidEvidence CfgIdentity else CfgUnknown CfgWorkLimit end
 else CfgUnknown CfgDocumentLimit.
Definition cfg_source_lr_diagnostic_bytes limits source model certificate :=
 if collecting_documents_within limits source model certificate then
 match cfg_source_lr_decode_inputs source model,cfg_lr_decode_packet certificate with
 |NumericInputInvalid,_|_,NumericInputInvalid=>LRInvalidEvidence CfgEncoding
 |NumericInputUnsupported,_|_,NumericInputUnsupported=>LRUnknown CfgInput
 |NumericInputDecoded(input,(theta,rho)),NumericInputDecoded packet=>
 if cfg_work_within limits(cfg_packet_certificate packet)then
 if cfg_source_packet_bound input model packet then
 cfg_lr_diagnostic_finite input theta rho(cfg_packet_certificate packet)
 else LRInvalidEvidence CfgIdentity else LRUnknown CfgWorkLimit end
 else LRUnknown CfgDocumentLimit.
Lemma cfg_source_packet_bound_exact input model packet :
 cfg_source_packet_bound input model packet=true ->
 cfg_packet_program packet=cfg_program_tokens(cfg_input_exit input)(cfg_input_code input) /\
 wire_integers(wire_words model [])=Some(cfg_packet_model packet).
Proof.
 unfold cfg_source_packet_bound.
 destruct(wire_integers(wire_words model []))as[tokens|]eqn:Ht;try discriminate.
 rewrite andb_true_iff,!wire_integer_list_equal_spec;intros[Hp Hm];subst;auto.
Qed.
Theorem cfg_source_accepted_refines limits source model certificate bound :
 cfg_source_diagnostic_bytes limits source model certificate=CfgAccepted bound ->
 exists input packet,
 cfg_source_decode_inputs source model=NumericInputDecoded input /\
 cfg_decode_packet certificate=NumericInputDecoded packet /\
 cfg_source_input_meaning source input /\
 cfg_source_packet_bound input model packet=true /\
 cfg_check_finite input(cfg_packet_certificate packet)=Some bound.
Proof.
 unfold cfg_source_diagnostic_bytes.
 destruct(collecting_documents_within limits source model certificate);try discriminate.
 destruct(cfg_source_decode_inputs source model)as[input| |]eqn:Hi;
 destruct(cfg_decode_packet certificate)as[packet| |]eqn:Hp;try discriminate.
 destruct(cfg_work_within limits(cfg_packet_certificate packet));try discriminate.
 destruct(cfg_source_packet_bound input model packet)eqn:Hb;try discriminate.
 intro H;apply cfg_diagnostic_finite_refines in H.
 exists input,packet;split;[reflexivity|];split;[reflexivity|];split.
 - eapply cfg_source_decode_meaning;exact Hi.
 - auto.
Qed.
Theorem cfg_source_lr_accepted_refines limits source model certificate bound :
 cfg_source_lr_diagnostic_bytes limits source model certificate=LRAccepted bound ->
 exists input theta rho packet,
 cfg_source_lr_decode_inputs source model=NumericInputDecoded(input,(theta,rho)) /\
 cfg_lr_decode_packet certificate=NumericInputDecoded packet /\
 cfg_source_input_meaning source input /\
 cfg_source_packet_bound input model packet=true /\
 cfg_lr_check_finite input theta rho(cfg_packet_certificate packet)=Some bound.
Proof.
 unfold cfg_source_lr_diagnostic_bytes.
 destruct(collecting_documents_within limits source model certificate);try discriminate.
 destruct(cfg_source_lr_decode_inputs source model)as[[input[theta rho]]| |]eqn:Hi;
 destruct(cfg_lr_decode_packet certificate)as[packet| |]eqn:Hp;try discriminate.
 destruct(cfg_work_within limits(cfg_packet_certificate packet));try discriminate.
 destruct(cfg_source_packet_bound input model packet)eqn:Hb;try discriminate.
 intro H;apply cfg_lr_diagnostic_finite_refines in H.
 exists input,theta,rho,packet;split;[reflexivity|];split;[reflexivity|];split.
 - eapply cfg_source_lr_decode_meaning;exact Hi.
 - auto.
Qed.
