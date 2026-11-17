From WcetProof Require Import SourceInputWork WireInputWork SourceBindingWork ConsumerWork ValidationWork CfgValidationWork MemoryValidationWork.
From WcetProof Require Import BudgetScanWork CertificateBudgetWork.
(* SPDX-License-Identifier: BSD-3-Clause
   The kernel loads independent assembly source before checking evidence.
   Identity is the verified loaded image plus the exact independent model. *)
From Stdlib Require Import List String Bool ZArith QArith.
From WcetProof Require Import Wire NumericInputWire CollectingBudget CfgBudget
 CfgComponentResult CfgFiniteCertificate CfgInputWire CfgBoundWire CfgDiagnostic
 CfgAssemblyInput CfgLRFinite LRInputWire LRBoundWire LRDiagnostic.
Import ListNotations.
From WcetProof Require Import WireConsumerPacketWork.
Definition cfg_source_packet_bound input model packet :=
 match wire_integers(wire_words model [])with
 |Some tokens=>wire_integer_list_equal
 (cfg_program_tokens(cfg_input_exit input)(cfg_input_code input))(cfg_packet_program packet) &&
 wire_integer_list_equal tokens(cfg_packet_model packet)
 |None=>false end.
Lemma cfg_source_binding_work_reference input model packet :
 fst(cfg_source_binding_work input model packet)=cfg_source_packet_bound input model packet.
Proof.
 unfold cfg_source_binding_work,cfg_source_packet_bound.
 apply source_binding_work_reference;reflexivity.
Qed.
Definition cfg_source_diagnostic_bytes_legacy limits source model certificate :=
 if fst(budget_documents_work limits source model certificate) then
 match cfg_source_decode_inputs source model,cfg_decode_packet_measured certificate with
 |NumericInputInvalid,_|_,NumericInputInvalid=>CfgInvalidEvidence CfgEncoding
 |NumericInputUnsupported,_|_,NumericInputUnsupported=>CfgUnknown CfgInput
 |NumericInputDecoded input,NumericInputDecoded packet=>
 if fst(cfg_work_within_work limits(cfg_packet_certificate packet)) then
 if cfg_source_packet_bound input model packet then
 cfg_diagnostic_finite input(cfg_packet_certificate packet)
 else CfgInvalidEvidence CfgIdentity else CfgUnknown CfgWorkLimit end
 else CfgUnknown CfgDocumentLimit.
Definition cfg_source_diagnostic_bytes_work limits source model certificate :=
 let documents:=budget_documents_work limits source model certificate in
 consumer_charge (ConsumerWork (snd documents) 0 0 0 validation_zero)
 (if fst documents then
 let inputs:=cfg_source_inputs_work input_conversion_invocation source model in
 let packet:=cfg_decode_packet_work input_conversion_invocation certificate in
 consumer_charge (ConsumerWork 0 (snd inputs+snd packet) 0 0 validation_zero)
 (match fst inputs,fst packet with
 |NumericInputInvalid,_|_,NumericInputInvalid=>(CfgInvalidEvidence CfgEncoding,consumer_zero)
 |NumericInputUnsupported,_|_,NumericInputUnsupported=>(CfgUnknown CfgInput,consumer_zero)
 |NumericInputDecoded input,NumericInputDecoded decoded=>
 let budget:=cfg_work_within_work limits(cfg_packet_certificate decoded) in
 consumer_charge (ConsumerWork 0 0 (snd budget) 0 validation_zero)
 (if fst budget then
 let binding:=cfg_source_binding_work input model decoded in
 consumer_charge (ConsumerWork 0 0 0 (snd binding) validation_zero)
 (if fst binding then
 let result:=cfg_validation_finite input (cfg_packet_certificate decoded) in
 (fst result,ConsumerWork 0 0 0 0 (snd result))
 else (CfgInvalidEvidence CfgIdentity,consumer_zero))
 else (CfgUnknown CfgWorkLimit,consumer_zero)) end)
 else (CfgUnknown CfgDocumentLimit,consumer_zero)).
Definition cfg_source_diagnostic_bytes limits source model certificate :=fst(cfg_source_diagnostic_bytes_work limits source model certificate).
Theorem cfg_source_diagnostic_bytes_measured_reference limits source model certificate :
 cfg_source_diagnostic_bytes limits source model certificate=cfg_source_diagnostic_bytes_legacy limits source model certificate.
Proof.
 unfold cfg_source_diagnostic_bytes,cfg_source_diagnostic_bytes_work,cfg_source_diagnostic_bytes_legacy.
 rewrite consumer_charge_reference;cbn zeta.
 destruct(fst(budget_documents_work limits source model certificate));[|reflexivity].
 rewrite consumer_charge_reference.
 rewrite cfg_source_inputs_work_reference by reflexivity.
 unfold cfg_decode_packet_measured.
 destruct(cfg_source_decode_inputs source model) as [input| |];
 destruct(fst(cfg_decode_packet_work input_conversion_invocation certificate)) as [packet| |];try reflexivity.
 rewrite consumer_charge_reference.
 destruct(fst(cfg_work_within_work limits(cfg_packet_certificate packet)));[|reflexivity].
 rewrite consumer_charge_reference.
 rewrite cfg_source_binding_work_reference.
 destruct(cfg_source_packet_bound input model packet);[|reflexivity].
 cbn [fst];apply cfg_validation_finite_reference.
Qed.
Definition cfg_source_lr_diagnostic_bytes_legacy limits source model certificate :=
 if fst(budget_documents_work limits source model certificate) then
 match cfg_source_lr_decode_inputs source model,cfg_lr_decode_packet_measured certificate with
 |NumericInputInvalid,_|_,NumericInputInvalid=>LRInvalidEvidence CfgEncoding
 |NumericInputUnsupported,_|_,NumericInputUnsupported=>LRUnknown CfgInput
 |NumericInputDecoded(input,(theta,rho)),NumericInputDecoded packet=>
 if fst(cfg_work_within_work limits(cfg_packet_certificate packet)) then
 if cfg_source_packet_bound input model packet then
 cfg_lr_diagnostic_finite input theta rho(cfg_packet_certificate packet)
 else LRInvalidEvidence CfgIdentity else LRUnknown CfgWorkLimit end
 else LRUnknown CfgDocumentLimit.
Definition cfg_source_lr_diagnostic_bytes_work limits source model certificate :=
 let documents:=budget_documents_work limits source model certificate in
 consumer_charge (ConsumerWork (snd documents) 0 0 0 validation_zero)
 (if fst documents then
 let inputs:=cfg_source_lr_inputs_work input_conversion_invocation source model in
 let packet:=cfg_lr_decode_packet_work input_conversion_invocation certificate in
 consumer_charge (ConsumerWork 0 (snd inputs+snd packet) 0 0 validation_zero)
 (match fst inputs,fst packet with
 |NumericInputInvalid,_|_,NumericInputInvalid=>(LRInvalidEvidence CfgEncoding,consumer_zero)
 |NumericInputUnsupported,_|_,NumericInputUnsupported=>(LRUnknown CfgInput,consumer_zero)
 |NumericInputDecoded (input,(theta,rho)),NumericInputDecoded decoded=>
 let budget:=cfg_work_within_work limits(cfg_packet_certificate decoded) in
 consumer_charge (ConsumerWork 0 0 (snd budget) 0 validation_zero)
 (if fst budget then
 let binding:=cfg_source_binding_work input model decoded in
 consumer_charge (ConsumerWork 0 0 0 (snd binding) validation_zero)
 (if fst binding then
 let result:=cfg_lr_diagnostic_finite_work input theta rho (cfg_packet_certificate decoded) in
 (fst result,ConsumerWork 0 0 0 0 (snd result))
 else (LRInvalidEvidence CfgIdentity,consumer_zero))
 else (LRUnknown CfgWorkLimit,consumer_zero)) end)
 else (LRUnknown CfgDocumentLimit,consumer_zero)).
Definition cfg_source_lr_diagnostic_bytes limits source model certificate :=fst(cfg_source_lr_diagnostic_bytes_work limits source model certificate).
Theorem cfg_source_lr_diagnostic_bytes_measured_reference limits source model certificate :
 cfg_source_lr_diagnostic_bytes limits source model certificate=cfg_source_lr_diagnostic_bytes_legacy limits source model certificate.
Proof.
 unfold cfg_source_lr_diagnostic_bytes,cfg_source_lr_diagnostic_bytes_work,cfg_source_lr_diagnostic_bytes_legacy.
 rewrite consumer_charge_reference;cbn zeta.
 destruct(fst(budget_documents_work limits source model certificate));[|reflexivity].
 rewrite consumer_charge_reference.
 rewrite cfg_source_lr_inputs_work_reference by reflexivity.
 unfold cfg_lr_decode_packet_measured.
 destruct(cfg_source_lr_decode_inputs source model) as [[input [theta rho]]| |];
 destruct(fst(cfg_lr_decode_packet_work input_conversion_invocation certificate)) as [packet| |];try reflexivity.
 rewrite consumer_charge_reference.
 destruct(fst(cfg_work_within_work limits(cfg_packet_certificate packet)));[|reflexivity].
 rewrite consumer_charge_reference.
 rewrite cfg_source_binding_work_reference.
 destruct(cfg_source_packet_bound input model packet);[|reflexivity].
 cbn [fst];reflexivity.
Qed.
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
 rewrite cfg_source_diagnostic_bytes_measured_reference.
 unfold cfg_source_diagnostic_bytes_legacy.
 rewrite ?budget_documents_reference, ?cfg_work_within_work_reference, ?memory_work_within_work_reference.
 rewrite cfg_decode_packet_measured_reference.
 destruct(collecting_documents_within limits source model certificate);try discriminate.
 destruct(cfg_source_decode_inputs source model)as[input| |]eqn:Hi;
 destruct(cfg_decode_packet certificate)as[packet| |]eqn:Hp;try discriminate.
 rewrite ?cfg_work_within_work_reference, ?memory_work_within_work_reference.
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
 rewrite cfg_source_lr_diagnostic_bytes_measured_reference.
 unfold cfg_source_lr_diagnostic_bytes_legacy.
 rewrite ?budget_documents_reference, ?cfg_work_within_work_reference, ?memory_work_within_work_reference.
 rewrite cfg_lr_decode_packet_measured_reference.
 destruct(collecting_documents_within limits source model certificate);try discriminate.
 destruct(cfg_source_lr_decode_inputs source model)as[[input[theta rho]]| |]eqn:Hi;
 destruct(cfg_lr_decode_packet certificate)as[packet| |]eqn:Hp;try discriminate.
 rewrite ?cfg_work_within_work_reference, ?memory_work_within_work_reference.
 destruct(cfg_work_within limits(cfg_packet_certificate packet));try discriminate.
 destruct(cfg_source_packet_bound input model packet)eqn:Hb;try discriminate.
 intro H;apply cfg_lr_diagnostic_finite_refines in H.
 exists input,theta,rho,packet;split;[reflexivity|];split;[reflexivity|];split.
 - eapply cfg_source_lr_decode_meaning;exact Hi.
 - auto.
Qed.
