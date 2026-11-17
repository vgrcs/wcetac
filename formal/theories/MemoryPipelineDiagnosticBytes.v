From WcetProof Require Import BudgetScanWork CertificateBudgetWork.
(* SPDX-License-Identifier: BSD-3-Clause
   Diagnostic byte interface; acceptance refines the existing budgeted route. *)
From Stdlib Require Import QArith.
From WcetProof Require Import MemoryPipelineDiagnostic CfgComponentResult MemoryPipelineBudget CollectingBudget
 NumericInputWire MemoryPipelineInputWire MemoryPipelineBoundWire.
From WcetProof Require Import WireInputWork.
From WcetProof Require Import WireConsumerPacketWork.
From WcetProof Require Import WireConsumerBindingWork.
Definition memory_diagnostic_bytes_legacy limits program_bytes model_bytes certificate_bytes :=
 if fst(budget_documents_work limits program_bytes model_bytes certificate_bytes) then
 match memory_decode_inputs_measured program_bytes model_bytes,memory_decode_packet_measured certificate_bytes with
 | NumericInputInvalid,_ | _,NumericInputInvalid=>MemoryInvalidEvidence CfgEncoding
 | NumericInputUnsupported,_ | _,NumericInputUnsupported=>MemoryUnknown CfgInput
 | NumericInputDecoded input,NumericInputDecoded packet=>
 if fst(memory_work_within_work limits (memory_packet_certificate packet)) then
 if memory_packet_bound_measured program_bytes model_bytes packet then
 memory_diagnostic_finite input (memory_packet_certificate packet)
 else MemoryInvalidEvidence CfgIdentity
 else MemoryUnknown CfgWorkLimit
 end else MemoryUnknown CfgDocumentLimit.
From WcetProof Require Import ConsumerWork ValidationWork MemoryValidationWork.
Definition memory_diagnostic_bytes_work limits program_bytes model_bytes certificate_bytes :=
 let documents:=budget_documents_work limits program_bytes model_bytes certificate_bytes in
 consumer_charge (ConsumerWork (snd documents) 0 0 0 validation_zero)
 (if fst documents then
 let inputs:=memory_decode_inputs_work input_conversion_invocation program_bytes model_bytes in
 let packet:=memory_decode_packet_work input_conversion_invocation certificate_bytes in
 consumer_charge (ConsumerWork 0 (snd inputs+snd packet) 0 0 validation_zero)
 (match fst inputs,fst packet with
 |NumericInputInvalid,_|_,NumericInputInvalid=>(MemoryInvalidEvidence CfgEncoding,consumer_zero)
 |NumericInputUnsupported,_|_,NumericInputUnsupported=>(MemoryUnknown CfgInput,consumer_zero)
 |NumericInputDecoded input,NumericInputDecoded decoded=>
 let budget:=memory_work_within_work limits (memory_packet_certificate decoded) in
 consumer_charge (ConsumerWork 0 0 (snd budget) 0 validation_zero)
 (if fst budget then
 let binding:=memory_packet_bound_work program_bytes model_bytes decoded in
 consumer_charge (ConsumerWork 0 0 0 (snd binding) validation_zero)
 (if fst binding then
 let result:=memory_validation_finite input (memory_packet_certificate decoded) in
 (fst result,ConsumerWork 0 0 0 0 (snd result))
 else (MemoryInvalidEvidence CfgIdentity,consumer_zero))
 else (MemoryUnknown CfgWorkLimit,consumer_zero))
 end)
 else (MemoryUnknown CfgDocumentLimit,consumer_zero)).
Definition memory_diagnostic_bytes limits program_bytes model_bytes certificate_bytes :=
 fst(memory_diagnostic_bytes_work limits program_bytes model_bytes certificate_bytes).
Theorem memory_diagnostic_bytes_measured_reference limits program_bytes model_bytes certificate_bytes :
 memory_diagnostic_bytes limits program_bytes model_bytes certificate_bytes=
 memory_diagnostic_bytes_legacy limits program_bytes model_bytes certificate_bytes.
Proof.
 unfold memory_diagnostic_bytes,memory_diagnostic_bytes_work,memory_diagnostic_bytes_legacy.
 rewrite consumer_charge_reference;cbn zeta.
 destruct(fst(budget_documents_work limits program_bytes model_bytes certificate_bytes));[|reflexivity].
 rewrite consumer_charge_reference.
 unfold memory_decode_inputs_measured,memory_decode_packet_measured.
 destruct(fst(memory_decode_inputs_work input_conversion_invocation program_bytes model_bytes));
 destruct(fst(memory_decode_packet_work input_conversion_invocation certificate_bytes));try reflexivity.
 rewrite consumer_charge_reference.
 destruct(fst(memory_work_within_work limits (memory_packet_certificate value0)));[|reflexivity].
 rewrite consumer_charge_reference.
 unfold memory_packet_bound_measured.
 destruct(fst(memory_packet_bound_work program_bytes model_bytes value0));[|reflexivity].
 cbn [fst];apply memory_validation_finite_reference.
Qed.
Theorem memory_diagnostic_bytes_refines limits program_bytes model_bytes certificate_bytes bound :
 memory_diagnostic_bytes limits program_bytes model_bytes certificate_bytes=MemoryAccepted bound ->
 memory_check_budgeted_bytes limits program_bytes model_bytes certificate_bytes=Some bound.
Proof.
 rewrite memory_diagnostic_bytes_measured_reference.
 unfold memory_diagnostic_bytes_legacy,memory_check_budgeted_bytes.
 rewrite ?budget_documents_reference, ?cfg_work_within_work_reference, ?memory_work_within_work_reference.
 rewrite memory_decode_packet_measured_reference.
 rewrite memory_decode_inputs_measured_reference.
 destruct (collecting_documents_within limits program_bytes model_bytes certificate_bytes); [|discriminate].
 destruct (memory_decode_inputs program_bytes model_bytes);
 destruct (memory_decode_packet certificate_bytes); try discriminate.
 rewrite ?cfg_work_within_work_reference, ?memory_work_within_work_reference.
 destruct (memory_work_within limits (memory_packet_certificate value0)); [|discriminate].
 rewrite memory_packet_bound_measured_reference.
 destruct (memory_packet_bound program_bytes model_bytes value0); [|discriminate].
 apply memory_diagnostic_finite_refines.
Qed.
Theorem memory_diagnostic_bytes_bound_refines limits program_bytes model_bytes certificate_bytes bound :
 memory_diagnostic_bytes limits program_bytes model_bytes certificate_bytes=MemoryAccepted bound ->
 memory_check_bound_bytes program_bytes model_bytes certificate_bytes=Some bound.
Proof.
 intro H; apply memory_diagnostic_bytes_refines in H.
 apply memory_budgeted_refines in H; exact (proj2 H).
Qed.
Theorem memory_diagnostic_document_limit limits program_bytes model_bytes certificate_bytes :
 collecting_documents_within limits program_bytes model_bytes certificate_bytes=false ->
 memory_diagnostic_bytes limits program_bytes model_bytes certificate_bytes=MemoryUnknown CfgDocumentLimit.
Proof. intro H; rewrite memory_diagnostic_bytes_measured_reference; unfold memory_diagnostic_bytes_legacy; rewrite budget_documents_reference,H; reflexivity. Qed.

From WcetProof Require Import MemoryPipelineFinite LocalMachineProgram MachineInstructions CollectingFinite AssemblyOrderValues CfgFiniteCertificate WordMemoryFinite
 MemoryPipelineTiming MemoryPipelineService MemoryPipelineMaximal LocalRoundTiming.
Theorem memory_diagnostic_bytes_maximal_bound limits input programBytes modelBytes certificateBytes bound file actualSigned actualUnsigned memory
 start departure labels events after finish :
 memory_decode_inputs programBytes modelBytes=NumericInputDecoded input ->
 memory_diagnostic_bytes limits programBytes modelBytes certificateBytes=MemoryAccepted bound ->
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
 apply memory_diagnostic_bytes_bound_refines in Hcheck.
 destruct(memory_bound_bytes_checked _ _ _ _ _ Hinput Hcheck) as [certificate Haccepted].
 eapply memory_finite_maximal_bound; eassumption.
Qed.
Theorem memory_diagnostic_bytes_no_infinite limits input programBytes modelBytes certificateBytes bound file actualSigned actualUnsigned memory states clocks labels events :
 memory_decode_inputs programBytes modelBytes=NumericInputDecoded input ->
 memory_diagnostic_bytes limits programBytes modelBytes certificateBytes=MemoryAccepted bound ->
 states 0%nat=memory_finite_initial input file actualSigned actualUnsigned memory ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers (fst (memory_input_region input)))) file ->
 order_flag_gamma (cfg_value_signed (fst (memory_input_region input))) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (fst (memory_input_region input))) actualUnsigned ->
 finite_memory_gamma (snd (memory_input_region input)) memory ->
 ~(forall n,memory_running_update (memory_finite_program input) (memory_finite_model input)
 (local_machine_delay (memory_input_parameters input)) (states n) (clocks n) (labels n) (events n) (states (S n)) (clocks (S n))).
Proof.
 intros Hinput Hcheck Hstart Hr Hs Hu Hm Hrun.
 apply memory_diagnostic_bytes_bound_refines in Hcheck.
 destruct(memory_bound_bytes_checked _ _ _ _ _ Hinput Hcheck) as [certificate Haccepted].
 eapply memory_finite_no_infinite; eassumption.
Qed.
