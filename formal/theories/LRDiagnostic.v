From WcetProof Require Import LRValidationWork ValidationWork ConsumerWork CfgValidationWork MemoryValidationWork.
From WcetProof Require Import BudgetScanWork CertificateBudgetWork.
(* SPDX-License-Identifier: BSD-3-Clause
   Acceptance is authorized only by the LR checker. Existing component
   diagnostics classify failures under the proved equal label-cost arithmetic.
   A disagreement with that diagnostic route is Unknown, never acceptance. *)
From Stdlib Require Import QArith.
From WcetProof Require Import NumericInputWire CollectingBudget CfgBudget MemoryPipelineBudget
 CfgBoundWire MemoryPipelineBoundWire CfgFiniteCertificate MemoryPipelineFinite LocalMachineProgram
 CfgComponentResult CfgDiagnostic MemoryPipelineDiagnostic LRLabelCharges
 CfgLRFinite LRInputWire LRBoundWire.
Inductive lr_result := LRAccepted (bound:Q) | LRInvalidEvidence (part:cfg_component) | LRUnknown (part:cfg_component).
From WcetProof Require Import WireInputWork.
From WcetProof Require Import WireConsumerPacketWork.
From WcetProof Require Import WireConsumerBindingWork.
Definition cfg_lr_diagnostic_input input theta rho :=
 CfgFiniteInput (cfg_input_code input)
 (LocalMachineParameters (local_machine_capacity(cfg_input_parameters input)) (lr_label_delay theta rho 1))
 (cfg_input_exit input) (cfg_input_region input).
Definition memory_lr_diagnostic_input input theta rho :=
 MemoryFiniteInput (memory_input_code input)
 (LocalMachineParameters (local_machine_capacity(memory_input_parameters input)) (lr_label_delay theta rho 1))
 (memory_input_exit input) (memory_input_region input) (memory_input_address_budget input).
Definition cfg_lr_diagnostic_finite_legacy input theta rho certificate :=
 match cfg_lr_check_finite input theta rho certificate with
 | Some bound=>LRAccepted bound
 | None=>match cfg_diagnostic_finite (cfg_lr_diagnostic_input input theta rho) certificate with
 | CfgInvalidEvidence part=>LRInvalidEvidence part
 | CfgUnknown part=>LRUnknown part
 | CfgAccepted _=>LRUnknown CfgInput end end.
Definition cfg_lr_diagnostic_finite_work input theta rho certificate :=
 let checked:=cfg_lr_validation_finite input theta rho certificate in
 validation_charge (snd checked)
 (match fst checked with
 |Some bound=>(LRAccepted bound,validation_zero)
 |None=>let fallback:=cfg_validation_finite (cfg_lr_diagnostic_input input theta rho) certificate in
 (match fst fallback with
 |CfgInvalidEvidence part=>LRInvalidEvidence part
 |CfgUnknown part=>LRUnknown part
 |CfgAccepted _=>LRUnknown CfgInput end,snd fallback) end).
Definition cfg_lr_diagnostic_finite input theta rho certificate :=
 fst(cfg_lr_diagnostic_finite_work input theta rho certificate).
Theorem cfg_lr_diagnostic_finite_measured_reference input theta rho certificate :
 cfg_lr_diagnostic_finite input theta rho certificate=
 cfg_lr_diagnostic_finite_legacy input theta rho certificate.
Proof.
 unfold cfg_lr_diagnostic_finite,cfg_lr_diagnostic_finite_work,cfg_lr_diagnostic_finite_legacy.
 rewrite validation_charge_reference;cbn zeta.
 rewrite cfg_lr_validation_finite_reference.
 destruct(cfg_lr_check_finite input theta rho certificate);[|cbn [fst];rewrite cfg_validation_finite_reference];reflexivity.
Qed.
Definition memory_lr_diagnostic_finite_legacy input theta rho certificate :=
 match memory_lr_check_finite input theta rho certificate with
 | Some bound=>LRAccepted bound
 | None=>match memory_diagnostic_finite (memory_lr_diagnostic_input input theta rho) certificate with
 | MemoryInvalidEvidence part=>LRInvalidEvidence part
 | MemoryUnknown part=>LRUnknown part
 | MemoryAccepted _=>LRUnknown CfgInput end end.
Definition memory_lr_diagnostic_finite_work input theta rho certificate :=
 let checked:=memory_lr_validation_finite input theta rho certificate in
 validation_charge (snd checked)
 (match fst checked with
 |Some bound=>(LRAccepted bound,validation_zero)
 |None=>let fallback:=memory_validation_finite (memory_lr_diagnostic_input input theta rho) certificate in
 (match fst fallback with
 |MemoryInvalidEvidence part=>LRInvalidEvidence part
 |MemoryUnknown part=>LRUnknown part
 |MemoryAccepted _=>LRUnknown CfgInput end,snd fallback) end).
Definition memory_lr_diagnostic_finite input theta rho certificate :=
 fst(memory_lr_diagnostic_finite_work input theta rho certificate).
Theorem memory_lr_diagnostic_finite_measured_reference input theta rho certificate :
 memory_lr_diagnostic_finite input theta rho certificate=
 memory_lr_diagnostic_finite_legacy input theta rho certificate.
Proof.
 unfold memory_lr_diagnostic_finite,memory_lr_diagnostic_finite_work,memory_lr_diagnostic_finite_legacy.
 rewrite validation_charge_reference;cbn zeta.
 rewrite memory_lr_validation_finite_reference.
 destruct(memory_lr_check_finite input theta rho certificate);[|cbn [fst];rewrite memory_validation_finite_reference];reflexivity.
Qed.

Lemma cfg_lr_diagnostic_finite_refines input theta rho certificate bound :
 cfg_lr_diagnostic_finite input theta rho certificate=LRAccepted bound ->
 cfg_lr_check_finite input theta rho certificate=Some bound.
Proof.
 rewrite cfg_lr_diagnostic_finite_measured_reference.
 unfold cfg_lr_diagnostic_finite_legacy.
 destruct (cfg_lr_check_finite input theta rho certificate); [intro H; inversion H; reflexivity|].
 destruct (cfg_diagnostic_finite _ _); discriminate.
Qed.
Definition cfg_lr_diagnostic_bytes_legacy limits program_bytes model_bytes certificate_bytes :=
 if fst(budget_documents_work limits program_bytes model_bytes certificate_bytes) then
 match cfg_lr_decode_inputs_measured program_bytes model_bytes,cfg_lr_decode_packet_measured certificate_bytes with
 |NumericInputInvalid,_|_,NumericInputInvalid=>LRInvalidEvidence CfgEncoding
 |NumericInputUnsupported,_|_,NumericInputUnsupported=>LRUnknown CfgInput
 |NumericInputDecoded(input,(theta,rho)),NumericInputDecoded packet=>
 if fst(cfg_work_within_work limits (cfg_packet_certificate packet)) then
 if cfg_packet_bound_measured program_bytes model_bytes packet then
 cfg_lr_diagnostic_finite input theta rho (cfg_packet_certificate packet)
 else LRInvalidEvidence CfgIdentity
 else LRUnknown CfgWorkLimit
 end else LRUnknown CfgDocumentLimit.
Definition cfg_lr_diagnostic_bytes_work limits program_bytes model_bytes certificate_bytes :=
 let documents:=budget_documents_work limits program_bytes model_bytes certificate_bytes in
 consumer_charge (ConsumerWork (snd documents) 0 0 0 validation_zero)
 (if fst documents then
 let inputs:=cfg_lr_decode_inputs_work input_conversion_invocation program_bytes model_bytes in
 let packet:=cfg_lr_decode_packet_work input_conversion_invocation certificate_bytes in
 consumer_charge (ConsumerWork 0 (snd inputs+snd packet) 0 0 validation_zero)
 (match fst inputs,fst packet with
 |NumericInputInvalid,_|_,NumericInputInvalid=>(LRInvalidEvidence CfgEncoding,consumer_zero)
 |NumericInputUnsupported,_|_,NumericInputUnsupported=>(LRUnknown CfgInput,consumer_zero)
 |NumericInputDecoded(input,(theta,rho)),NumericInputDecoded decoded=>
 let budget:=cfg_work_within_work limits (cfg_packet_certificate decoded) in
 consumer_charge (ConsumerWork 0 0 (snd budget) 0 validation_zero)
 (if fst budget then
 let binding:=cfg_packet_bound_work program_bytes model_bytes decoded in
 consumer_charge (ConsumerWork 0 0 0 (snd binding) validation_zero)
 (if fst binding then
 let result:=cfg_lr_diagnostic_finite_work input theta rho (cfg_packet_certificate decoded) in
 (fst result,ConsumerWork 0 0 0 0 (snd result))
 else (LRInvalidEvidence CfgIdentity,consumer_zero))
 else (LRUnknown CfgWorkLimit,consumer_zero)) end)
 else (LRUnknown CfgDocumentLimit,consumer_zero)).
Definition cfg_lr_diagnostic_bytes limits program_bytes model_bytes certificate_bytes :=
 fst(cfg_lr_diagnostic_bytes_work limits program_bytes model_bytes certificate_bytes).
Theorem cfg_lr_diagnostic_bytes_measured_reference limits program_bytes model_bytes certificate_bytes :
 cfg_lr_diagnostic_bytes limits program_bytes model_bytes certificate_bytes=
 cfg_lr_diagnostic_bytes_legacy limits program_bytes model_bytes certificate_bytes.
Proof.
 unfold cfg_lr_diagnostic_bytes,cfg_lr_diagnostic_bytes_work,cfg_lr_diagnostic_bytes_legacy.
 rewrite consumer_charge_reference;cbn zeta.
 destruct(fst(budget_documents_work limits program_bytes model_bytes certificate_bytes));[|reflexivity].
 rewrite consumer_charge_reference.
 unfold cfg_lr_decode_inputs_measured,cfg_lr_decode_packet_measured.
 destruct(fst(cfg_lr_decode_inputs_work input_conversion_invocation program_bytes model_bytes)) as [[input [theta rho]]| |];
 destruct(fst(cfg_lr_decode_packet_work input_conversion_invocation certificate_bytes)) as [packet| |];try reflexivity.
 rewrite consumer_charge_reference.
 destruct(fst(cfg_work_within_work limits (cfg_packet_certificate packet)));[|reflexivity].
 rewrite consumer_charge_reference;unfold cfg_packet_bound_measured.
 destruct(fst(cfg_packet_bound_work program_bytes model_bytes packet));reflexivity.
Qed.
Theorem cfg_lr_diagnostic_bytes_refines limits program_bytes model_bytes certificate_bytes bound :
 cfg_lr_diagnostic_bytes limits program_bytes model_bytes certificate_bytes=LRAccepted bound ->
 cfg_lr_check_bound_bytes program_bytes model_bytes certificate_bytes=Some bound.
Proof.
 rewrite cfg_lr_diagnostic_bytes_measured_reference.
 unfold cfg_lr_diagnostic_bytes_legacy,cfg_lr_check_bound_bytes.
 rewrite ?budget_documents_reference, ?cfg_work_within_work_reference, ?memory_work_within_work_reference.
 rewrite cfg_lr_decode_packet_measured_reference.
 rewrite cfg_lr_decode_inputs_measured_reference.
 destruct (collecting_documents_within limits program_bytes model_bytes certificate_bytes); [|discriminate].
 destruct (cfg_lr_decode_inputs program_bytes model_bytes) as [[input [theta rho]]| |];
 destruct (cfg_lr_decode_packet certificate_bytes) as [packet| |]; try discriminate.
 rewrite ?cfg_work_within_work_reference, ?memory_work_within_work_reference.
 destruct (cfg_work_within limits (cfg_packet_certificate packet)); [|discriminate].
 rewrite cfg_packet_bound_measured_reference.
 destruct (cfg_packet_bound program_bytes model_bytes packet); [|discriminate].
 apply cfg_lr_diagnostic_finite_refines.
Qed.

Lemma memory_lr_diagnostic_finite_refines input theta rho certificate bound :
 memory_lr_diagnostic_finite input theta rho certificate=LRAccepted bound ->
 memory_lr_check_finite input theta rho certificate=Some bound.
Proof.
 rewrite memory_lr_diagnostic_finite_measured_reference.
 unfold memory_lr_diagnostic_finite_legacy.
 destruct (memory_lr_check_finite input theta rho certificate); [intro H; inversion H; reflexivity|].
 destruct (memory_diagnostic_finite _ _); discriminate.
Qed.
Definition memory_lr_diagnostic_bytes_legacy limits program_bytes model_bytes certificate_bytes :=
 if fst(budget_documents_work limits program_bytes model_bytes certificate_bytes) then
 match memory_lr_decode_inputs_measured program_bytes model_bytes,memory_lr_decode_packet_measured certificate_bytes with
 |NumericInputInvalid,_|_,NumericInputInvalid=>LRInvalidEvidence CfgEncoding
 |NumericInputUnsupported,_|_,NumericInputUnsupported=>LRUnknown CfgInput
 |NumericInputDecoded(input,(theta,rho)),NumericInputDecoded packet=>
 if fst(memory_work_within_work limits (memory_packet_certificate packet)) then
 if memory_packet_bound_measured program_bytes model_bytes packet then
 memory_lr_diagnostic_finite input theta rho (memory_packet_certificate packet)
 else LRInvalidEvidence CfgIdentity
 else LRUnknown CfgWorkLimit
 end else LRUnknown CfgDocumentLimit.
Definition memory_lr_diagnostic_bytes_work limits program_bytes model_bytes certificate_bytes :=
 let documents:=budget_documents_work limits program_bytes model_bytes certificate_bytes in
 consumer_charge (ConsumerWork (snd documents) 0 0 0 validation_zero)
 (if fst documents then
 let inputs:=memory_lr_decode_inputs_work input_conversion_invocation program_bytes model_bytes in
 let packet:=memory_lr_decode_packet_work input_conversion_invocation certificate_bytes in
 consumer_charge (ConsumerWork 0 (snd inputs+snd packet) 0 0 validation_zero)
 (match fst inputs,fst packet with
 |NumericInputInvalid,_|_,NumericInputInvalid=>(LRInvalidEvidence CfgEncoding,consumer_zero)
 |NumericInputUnsupported,_|_,NumericInputUnsupported=>(LRUnknown CfgInput,consumer_zero)
 |NumericInputDecoded(input,(theta,rho)),NumericInputDecoded decoded=>
 let budget:=memory_work_within_work limits (memory_packet_certificate decoded) in
 consumer_charge (ConsumerWork 0 0 (snd budget) 0 validation_zero)
 (if fst budget then
 let binding:=memory_packet_bound_work program_bytes model_bytes decoded in
 consumer_charge (ConsumerWork 0 0 0 (snd binding) validation_zero)
 (if fst binding then
 let result:=memory_lr_diagnostic_finite_work input theta rho (memory_packet_certificate decoded) in
 (fst result,ConsumerWork 0 0 0 0 (snd result))
 else (LRInvalidEvidence CfgIdentity,consumer_zero))
 else (LRUnknown CfgWorkLimit,consumer_zero)) end)
 else (LRUnknown CfgDocumentLimit,consumer_zero)).
Definition memory_lr_diagnostic_bytes limits program_bytes model_bytes certificate_bytes :=
 fst(memory_lr_diagnostic_bytes_work limits program_bytes model_bytes certificate_bytes).
Theorem memory_lr_diagnostic_bytes_measured_reference limits program_bytes model_bytes certificate_bytes :
 memory_lr_diagnostic_bytes limits program_bytes model_bytes certificate_bytes=
 memory_lr_diagnostic_bytes_legacy limits program_bytes model_bytes certificate_bytes.
Proof.
 unfold memory_lr_diagnostic_bytes,memory_lr_diagnostic_bytes_work,memory_lr_diagnostic_bytes_legacy.
 rewrite consumer_charge_reference;cbn zeta.
 destruct(fst(budget_documents_work limits program_bytes model_bytes certificate_bytes));[|reflexivity].
 rewrite consumer_charge_reference.
 unfold memory_lr_decode_inputs_measured,memory_lr_decode_packet_measured.
 destruct(fst(memory_lr_decode_inputs_work input_conversion_invocation program_bytes model_bytes)) as [[input [theta rho]]| |];
 destruct(fst(memory_lr_decode_packet_work input_conversion_invocation certificate_bytes)) as [packet| |];try reflexivity.
 rewrite consumer_charge_reference.
 destruct(fst(memory_work_within_work limits (memory_packet_certificate packet)));[|reflexivity].
 rewrite consumer_charge_reference;unfold memory_packet_bound_measured.
 destruct(fst(memory_packet_bound_work program_bytes model_bytes packet));reflexivity.
Qed.
Theorem memory_lr_diagnostic_bytes_refines limits program_bytes model_bytes certificate_bytes bound :
 memory_lr_diagnostic_bytes limits program_bytes model_bytes certificate_bytes=LRAccepted bound ->
 memory_lr_check_bound_bytes program_bytes model_bytes certificate_bytes=Some bound.
Proof.
 rewrite memory_lr_diagnostic_bytes_measured_reference.
 unfold memory_lr_diagnostic_bytes_legacy,memory_lr_check_bound_bytes.
 rewrite ?budget_documents_reference, ?cfg_work_within_work_reference, ?memory_work_within_work_reference.
 rewrite memory_lr_decode_packet_measured_reference.
 rewrite memory_lr_decode_inputs_measured_reference.
 destruct (collecting_documents_within limits program_bytes model_bytes certificate_bytes); [|discriminate].
 destruct (memory_lr_decode_inputs program_bytes model_bytes) as [[input [theta rho]]| |];
 destruct (memory_lr_decode_packet certificate_bytes) as [packet| |]; try discriminate.
 rewrite ?cfg_work_within_work_reference, ?memory_work_within_work_reference.
 destruct (memory_work_within limits (memory_packet_certificate packet)); [|discriminate].
 rewrite memory_packet_bound_measured_reference.
 destruct (memory_packet_bound program_bytes model_bytes packet); [|discriminate].
 apply memory_lr_diagnostic_finite_refines.
Qed.
