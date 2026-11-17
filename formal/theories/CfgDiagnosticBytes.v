From WcetProof Require Import BudgetScanWork CertificateBudgetWork.
(* SPDX-License-Identifier: BSD-3-Clause
   Diagnostic byte interface; acceptance refines the existing budgeted route. *)
From Stdlib Require Import QArith.
From WcetProof Require Import CfgDiagnostic CfgComponentResult CfgBudget CollectingBudget
 NumericInputWire CfgInputWire CfgBoundWire.
From WcetProof Require Import WireInputWork.
From WcetProof Require Import WireConsumerPacketWork.
From WcetProof Require Import WireConsumerBindingWork.
Definition cfg_diagnostic_bytes_legacy limits program_bytes model_bytes certificate_bytes :=
 if fst(budget_documents_work limits program_bytes model_bytes certificate_bytes) then
 match cfg_decode_inputs_measured program_bytes model_bytes,cfg_decode_packet_measured certificate_bytes with
 | NumericInputInvalid,_ | _,NumericInputInvalid=>CfgInvalidEvidence CfgEncoding
 | NumericInputUnsupported,_ | _,NumericInputUnsupported=>CfgUnknown CfgInput
 | NumericInputDecoded input,NumericInputDecoded packet=>
 if fst(cfg_work_within_work limits (cfg_packet_certificate packet)) then
 if cfg_packet_bound_measured program_bytes model_bytes packet then
 cfg_diagnostic_finite input (cfg_packet_certificate packet)
 else CfgInvalidEvidence CfgIdentity
 else CfgUnknown CfgWorkLimit
 end else CfgUnknown CfgDocumentLimit.
From WcetProof Require Import ConsumerWork ValidationWork CfgValidationWork.
Definition cfg_diagnostic_bytes_work limits program_bytes model_bytes certificate_bytes :=
 let documents:=budget_documents_work limits program_bytes model_bytes certificate_bytes in
 consumer_charge (ConsumerWork (snd documents) 0 0 0 validation_zero)
 (if fst documents then
 let inputs:=cfg_decode_inputs_work input_conversion_invocation program_bytes model_bytes in
 let packet:=cfg_decode_packet_work input_conversion_invocation certificate_bytes in
 consumer_charge (ConsumerWork 0 (snd inputs+snd packet) 0 0 validation_zero)
 (match fst inputs,fst packet with
 |NumericInputInvalid,_|_,NumericInputInvalid=>(CfgInvalidEvidence CfgEncoding,consumer_zero)
 |NumericInputUnsupported,_|_,NumericInputUnsupported=>(CfgUnknown CfgInput,consumer_zero)
 |NumericInputDecoded input,NumericInputDecoded decoded=>
 let budget:=cfg_work_within_work limits (cfg_packet_certificate decoded) in
 consumer_charge (ConsumerWork 0 0 (snd budget) 0 validation_zero)
 (if fst budget then
 let binding:=cfg_packet_bound_work program_bytes model_bytes decoded in
 consumer_charge (ConsumerWork 0 0 0 (snd binding) validation_zero)
 (if fst binding then
 let result:=cfg_validation_finite input (cfg_packet_certificate decoded) in
 (fst result,ConsumerWork 0 0 0 0 (snd result))
 else (CfgInvalidEvidence CfgIdentity,consumer_zero))
 else (CfgUnknown CfgWorkLimit,consumer_zero))
 end)
 else (CfgUnknown CfgDocumentLimit,consumer_zero)).
Definition cfg_diagnostic_bytes limits program_bytes model_bytes certificate_bytes :=
 fst(cfg_diagnostic_bytes_work limits program_bytes model_bytes certificate_bytes).
Theorem cfg_diagnostic_bytes_measured_reference limits program_bytes model_bytes certificate_bytes :
 cfg_diagnostic_bytes limits program_bytes model_bytes certificate_bytes=
 cfg_diagnostic_bytes_legacy limits program_bytes model_bytes certificate_bytes.
Proof.
 unfold cfg_diagnostic_bytes,cfg_diagnostic_bytes_work,cfg_diagnostic_bytes_legacy.
 rewrite consumer_charge_reference;cbn zeta.
 destruct(fst(budget_documents_work limits program_bytes model_bytes certificate_bytes));[|reflexivity].
 rewrite consumer_charge_reference.
 unfold cfg_decode_inputs_measured,cfg_decode_packet_measured.
 destruct(fst(cfg_decode_inputs_work input_conversion_invocation program_bytes model_bytes));
 destruct(fst(cfg_decode_packet_work input_conversion_invocation certificate_bytes));try reflexivity.
 rewrite consumer_charge_reference.
 destruct(fst(cfg_work_within_work limits (cfg_packet_certificate value0)));[|reflexivity].
 rewrite consumer_charge_reference.
 unfold cfg_packet_bound_measured.
 destruct(fst(cfg_packet_bound_work program_bytes model_bytes value0));[|reflexivity].
 cbn [fst];apply cfg_validation_finite_reference.
Qed.
Theorem cfg_diagnostic_bytes_refines limits program_bytes model_bytes certificate_bytes bound :
 cfg_diagnostic_bytes limits program_bytes model_bytes certificate_bytes=CfgAccepted bound ->
 cfg_check_budgeted_bytes limits program_bytes model_bytes certificate_bytes=Some bound.
Proof.
 rewrite cfg_diagnostic_bytes_measured_reference.
 unfold cfg_diagnostic_bytes_legacy,cfg_check_budgeted_bytes.
 rewrite ?budget_documents_reference, ?cfg_work_within_work_reference, ?memory_work_within_work_reference.
 rewrite cfg_decode_packet_measured_reference.
 rewrite cfg_decode_inputs_measured_reference.
 destruct (collecting_documents_within limits program_bytes model_bytes certificate_bytes); [|discriminate].
 destruct (cfg_decode_inputs program_bytes model_bytes);
 destruct (cfg_decode_packet certificate_bytes); try discriminate.
 rewrite ?cfg_work_within_work_reference, ?memory_work_within_work_reference.
 destruct (cfg_work_within limits (cfg_packet_certificate value0)); [|discriminate].
 rewrite cfg_packet_bound_measured_reference.
 destruct (cfg_packet_bound program_bytes model_bytes value0); [|discriminate].
 apply cfg_diagnostic_finite_refines.
Qed.
Theorem cfg_diagnostic_bytes_bound_refines limits program_bytes model_bytes certificate_bytes bound :
 cfg_diagnostic_bytes limits program_bytes model_bytes certificate_bytes=CfgAccepted bound ->
 cfg_check_bound_bytes program_bytes model_bytes certificate_bytes=Some bound.
Proof.
 intro H; apply cfg_diagnostic_bytes_refines in H.
 apply cfg_budgeted_refines in H; exact (proj2 H).
Qed.
Theorem cfg_diagnostic_document_limit limits program_bytes model_bytes certificate_bytes :
 collecting_documents_within limits program_bytes model_bytes certificate_bytes=false ->
 cfg_diagnostic_bytes limits program_bytes model_bytes certificate_bytes=CfgUnknown CfgDocumentLimit.
Proof. intro H; rewrite cfg_diagnostic_bytes_measured_reference; unfold cfg_diagnostic_bytes_legacy; rewrite budget_documents_reference,H; reflexivity. Qed.
