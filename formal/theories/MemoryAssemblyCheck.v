From WcetProof Require Import SourceInputWork WireInputWork SourceBindingWork ConsumerWork ValidationWork CfgValidationWork MemoryValidationWork.
From WcetProof Require Import BudgetScanWork CertificateBudgetWork.
(* SPDX-License-Identifier: BSD-3-Clause; source-derived memory checking. *)
From Stdlib Require Import List String Bool ZArith QArith.
From WcetProof Require Import Wire NumericInputWire CollectingBudget MemoryPipelineBudget
 CfgComponentResult MemoryPipelineFinite MemoryPipelineInputWire MemoryPipelineBoundWire MemoryPipelineDiagnostic
 MemoryAssemblyInput CfgLRFinite LRInputWire LRBoundWire LRDiagnostic.
Import ListNotations.
From WcetProof Require Import WireConsumerPacketWork.
Definition memory_source_packet_bound input model packet :=
 match wire_integers(wire_words model [])with
 |Some tokens=>wire_integer_list_equal
 (memory_program_tokens(memory_input_exit input)(memory_input_code input))(memory_packet_program packet) &&
 wire_integer_list_equal tokens(memory_packet_model packet)
 |None=>false end.
Lemma memory_source_binding_work_reference input model packet :
 fst(memory_source_binding_work input model packet)=memory_source_packet_bound input model packet.
Proof.
 unfold memory_source_binding_work,memory_source_packet_bound.
 apply source_binding_work_reference;reflexivity.
Qed.
Definition memory_source_diagnostic_bytes_legacy limits source model certificate :=
 if fst(budget_documents_work limits source model certificate) then
 match memory_source_decode_inputs source model,memory_decode_packet_measured certificate with
 |NumericInputInvalid,_|_,NumericInputInvalid=>MemoryInvalidEvidence CfgEncoding
 |NumericInputUnsupported,_|_,NumericInputUnsupported=>MemoryUnknown CfgInput
 |NumericInputDecoded input,NumericInputDecoded packet=>
 if fst(memory_work_within_work limits(memory_packet_certificate packet)) then
 if memory_source_packet_bound input model packet then
 memory_diagnostic_finite input(memory_packet_certificate packet)
 else MemoryInvalidEvidence CfgIdentity else MemoryUnknown CfgWorkLimit end
 else MemoryUnknown CfgDocumentLimit.
Definition memory_source_diagnostic_bytes_work limits source model certificate :=
 let documents:=budget_documents_work limits source model certificate in
 consumer_charge (ConsumerWork (snd documents) 0 0 0 validation_zero)
 (if fst documents then
 let inputs:=memory_source_inputs_work input_conversion_invocation source model in
 let packet:=memory_decode_packet_work input_conversion_invocation certificate in
 consumer_charge (ConsumerWork 0 (snd inputs+snd packet) 0 0 validation_zero)
 (match fst inputs,fst packet with
 |NumericInputInvalid,_|_,NumericInputInvalid=>(MemoryInvalidEvidence CfgEncoding,consumer_zero)
 |NumericInputUnsupported,_|_,NumericInputUnsupported=>(MemoryUnknown CfgInput,consumer_zero)
 |NumericInputDecoded input,NumericInputDecoded decoded=>
 let budget:=memory_work_within_work limits(memory_packet_certificate decoded) in
 consumer_charge (ConsumerWork 0 0 (snd budget) 0 validation_zero)
 (if fst budget then
 let binding:=memory_source_binding_work input model decoded in
 consumer_charge (ConsumerWork 0 0 0 (snd binding) validation_zero)
 (if fst binding then
 let result:=memory_validation_finite input (memory_packet_certificate decoded) in
 (fst result,ConsumerWork 0 0 0 0 (snd result))
 else (MemoryInvalidEvidence CfgIdentity,consumer_zero))
 else (MemoryUnknown CfgWorkLimit,consumer_zero)) end)
 else (MemoryUnknown CfgDocumentLimit,consumer_zero)).
Definition memory_source_diagnostic_bytes limits source model certificate :=fst(memory_source_diagnostic_bytes_work limits source model certificate).
Theorem memory_source_diagnostic_bytes_measured_reference limits source model certificate :
 memory_source_diagnostic_bytes limits source model certificate=memory_source_diagnostic_bytes_legacy limits source model certificate.
Proof.
 unfold memory_source_diagnostic_bytes,memory_source_diagnostic_bytes_work,memory_source_diagnostic_bytes_legacy.
 rewrite consumer_charge_reference;cbn zeta.
 destruct(fst(budget_documents_work limits source model certificate));[|reflexivity].
 rewrite consumer_charge_reference.
 rewrite memory_source_inputs_work_reference by reflexivity.
 unfold memory_decode_packet_measured.
 destruct(memory_source_decode_inputs source model) as [input| |];
 destruct(fst(memory_decode_packet_work input_conversion_invocation certificate)) as [packet| |];try reflexivity.
 rewrite consumer_charge_reference.
 destruct(fst(memory_work_within_work limits(memory_packet_certificate packet)));[|reflexivity].
 rewrite consumer_charge_reference.
 rewrite memory_source_binding_work_reference.
 destruct(memory_source_packet_bound input model packet);[|reflexivity].
 cbn [fst];apply memory_validation_finite_reference.
Qed.
Definition memory_source_lr_diagnostic_bytes_legacy limits source model certificate :=
 if fst(budget_documents_work limits source model certificate) then
 match memory_source_lr_decode_inputs source model,memory_lr_decode_packet_measured certificate with
 |NumericInputInvalid,_|_,NumericInputInvalid=>LRInvalidEvidence CfgEncoding
 |NumericInputUnsupported,_|_,NumericInputUnsupported=>LRUnknown CfgInput
 |NumericInputDecoded(input,(theta,rho)),NumericInputDecoded packet=>
 if fst(memory_work_within_work limits(memory_packet_certificate packet)) then
 if memory_source_packet_bound input model packet then
 memory_lr_diagnostic_finite input theta rho(memory_packet_certificate packet)
 else LRInvalidEvidence CfgIdentity else LRUnknown CfgWorkLimit end
 else LRUnknown CfgDocumentLimit.
Definition memory_source_lr_diagnostic_bytes_work limits source model certificate :=
 let documents:=budget_documents_work limits source model certificate in
 consumer_charge (ConsumerWork (snd documents) 0 0 0 validation_zero)
 (if fst documents then
 let inputs:=memory_source_lr_inputs_work input_conversion_invocation source model in
 let packet:=memory_lr_decode_packet_work input_conversion_invocation certificate in
 consumer_charge (ConsumerWork 0 (snd inputs+snd packet) 0 0 validation_zero)
 (match fst inputs,fst packet with
 |NumericInputInvalid,_|_,NumericInputInvalid=>(LRInvalidEvidence CfgEncoding,consumer_zero)
 |NumericInputUnsupported,_|_,NumericInputUnsupported=>(LRUnknown CfgInput,consumer_zero)
 |NumericInputDecoded (input,(theta,rho)),NumericInputDecoded decoded=>
 let budget:=memory_work_within_work limits(memory_packet_certificate decoded) in
 consumer_charge (ConsumerWork 0 0 (snd budget) 0 validation_zero)
 (if fst budget then
 let binding:=memory_source_binding_work input model decoded in
 consumer_charge (ConsumerWork 0 0 0 (snd binding) validation_zero)
 (if fst binding then
 let result:=memory_lr_diagnostic_finite_work input theta rho (memory_packet_certificate decoded) in
 (fst result,ConsumerWork 0 0 0 0 (snd result))
 else (LRInvalidEvidence CfgIdentity,consumer_zero))
 else (LRUnknown CfgWorkLimit,consumer_zero)) end)
 else (LRUnknown CfgDocumentLimit,consumer_zero)).
Definition memory_source_lr_diagnostic_bytes limits source model certificate :=fst(memory_source_lr_diagnostic_bytes_work limits source model certificate).
Theorem memory_source_lr_diagnostic_bytes_measured_reference limits source model certificate :
 memory_source_lr_diagnostic_bytes limits source model certificate=memory_source_lr_diagnostic_bytes_legacy limits source model certificate.
Proof.
 unfold memory_source_lr_diagnostic_bytes,memory_source_lr_diagnostic_bytes_work,memory_source_lr_diagnostic_bytes_legacy.
 rewrite consumer_charge_reference;cbn zeta.
 destruct(fst(budget_documents_work limits source model certificate));[|reflexivity].
 rewrite consumer_charge_reference.
 rewrite memory_source_lr_inputs_work_reference by reflexivity.
 unfold memory_lr_decode_packet_measured.
 destruct(memory_source_lr_decode_inputs source model) as [[input [theta rho]]| |];
 destruct(fst(memory_lr_decode_packet_work input_conversion_invocation certificate)) as [packet| |];try reflexivity.
 rewrite consumer_charge_reference.
 destruct(fst(memory_work_within_work limits(memory_packet_certificate packet)));[|reflexivity].
 rewrite consumer_charge_reference.
 rewrite memory_source_binding_work_reference.
 destruct(memory_source_packet_bound input model packet);[|reflexivity].
 cbn [fst];reflexivity.
Qed.
Lemma memory_source_packet_bound_exact input model packet :
 memory_source_packet_bound input model packet=true ->
 memory_packet_program packet=memory_program_tokens(memory_input_exit input)(memory_input_code input) /\
 wire_integers(wire_words model [])=Some(memory_packet_model packet).
Proof.
 unfold memory_source_packet_bound.
 destruct(wire_integers(wire_words model []))as[tokens|]eqn:Ht;try discriminate.
 rewrite andb_true_iff,!wire_integer_list_equal_spec;intros[Hp Hm];subst;auto.
Qed.
Theorem memory_source_accepted_refines limits source model certificate bound :
 memory_source_diagnostic_bytes limits source model certificate=MemoryAccepted bound ->
 exists input packet,
 memory_source_decode_inputs source model=NumericInputDecoded input /\
 memory_decode_packet certificate=NumericInputDecoded packet /\
 memory_source_input_meaning source input /\
 memory_source_packet_bound input model packet=true /\
 memory_check_finite input(memory_packet_certificate packet)=Some bound.
Proof.
 rewrite memory_source_diagnostic_bytes_measured_reference.
 unfold memory_source_diagnostic_bytes_legacy.
 rewrite ?budget_documents_reference, ?cfg_work_within_work_reference, ?memory_work_within_work_reference.
 rewrite memory_decode_packet_measured_reference.
 destruct(collecting_documents_within limits source model certificate);try discriminate.
 destruct(memory_source_decode_inputs source model)as[input| |]eqn:Hi;
 destruct(memory_decode_packet certificate)as[packet| |]eqn:Hp;try discriminate.
 rewrite ?cfg_work_within_work_reference, ?memory_work_within_work_reference.
 destruct(memory_work_within limits(memory_packet_certificate packet));try discriminate.
 destruct(memory_source_packet_bound input model packet)eqn:Hb;try discriminate.
 intro H;apply memory_diagnostic_finite_refines in H.
 exists input,packet;split;[reflexivity|];split;[reflexivity|];split.
 - eapply memory_source_decode_meaning;exact Hi.
 - auto.
Qed.
Theorem memory_source_lr_accepted_refines limits source model certificate bound :
 memory_source_lr_diagnostic_bytes limits source model certificate=LRAccepted bound ->
 exists input theta rho packet,
 memory_source_lr_decode_inputs source model=NumericInputDecoded(input,(theta,rho)) /\
 memory_lr_decode_packet certificate=NumericInputDecoded packet /\
 memory_source_input_meaning source input /\
 memory_source_packet_bound input model packet=true /\
 memory_lr_check_finite input theta rho(memory_packet_certificate packet)=Some bound.
Proof.
 rewrite memory_source_lr_diagnostic_bytes_measured_reference.
 unfold memory_source_lr_diagnostic_bytes_legacy.
 rewrite ?budget_documents_reference, ?cfg_work_within_work_reference, ?memory_work_within_work_reference.
 rewrite memory_lr_decode_packet_measured_reference.
 destruct(collecting_documents_within limits source model certificate);try discriminate.
 destruct(memory_source_lr_decode_inputs source model)as[[input[theta rho]]| |]eqn:Hi;
 destruct(memory_lr_decode_packet certificate)as[packet| |]eqn:Hp;try discriminate.
 rewrite ?cfg_work_within_work_reference, ?memory_work_within_work_reference.
 destruct(memory_work_within limits(memory_packet_certificate packet));try discriminate.
 destruct(memory_source_packet_bound input model packet)eqn:Hb;try discriminate.
 intro H;apply memory_lr_diagnostic_finite_refines in H.
 exists input,theta,rho,packet;split;[reflexivity|];split;[reflexivity|];split.
 - eapply memory_source_lr_decode_meaning;exact Hi.
 - auto.
Qed.
