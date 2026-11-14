(* SPDX-License-Identifier: BSD-3-Clause
   Diagnostic byte interface; acceptance refines the existing budgeted route. *)
From Stdlib Require Import QArith.
From WcetProof Require Import MemoryPipelineDiagnostic CfgComponentResult MemoryPipelineBudget CollectingBudget
 NumericInputWire MemoryPipelineInputWire MemoryPipelineBoundWire.
Definition memory_diagnostic_bytes limits program_bytes model_bytes certificate_bytes :=
 if collecting_documents_within limits program_bytes model_bytes certificate_bytes then
 match memory_decode_inputs program_bytes model_bytes,memory_decode_packet certificate_bytes with
 | NumericInputInvalid,_ | _,NumericInputInvalid=>MemoryInvalidEvidence CfgEncoding
 | NumericInputUnsupported,_ | _,NumericInputUnsupported=>MemoryUnknown CfgInput
 | NumericInputDecoded input,NumericInputDecoded packet=>
 if memory_work_within limits (memory_packet_certificate packet) then
 if memory_packet_bound program_bytes model_bytes packet then
 memory_diagnostic_finite input (memory_packet_certificate packet)
 else MemoryInvalidEvidence CfgIdentity
 else MemoryUnknown CfgWorkLimit
 end else MemoryUnknown CfgDocumentLimit.
Theorem memory_diagnostic_bytes_refines limits program_bytes model_bytes certificate_bytes bound :
 memory_diagnostic_bytes limits program_bytes model_bytes certificate_bytes=MemoryAccepted bound ->
 memory_check_budgeted_bytes limits program_bytes model_bytes certificate_bytes=Some bound.
Proof.
 unfold memory_diagnostic_bytes,memory_check_budgeted_bytes.
 destruct (collecting_documents_within limits program_bytes model_bytes certificate_bytes); [|discriminate].
 destruct (memory_decode_inputs program_bytes model_bytes);
 destruct (memory_decode_packet certificate_bytes); try discriminate.
 destruct (memory_work_within limits (memory_packet_certificate value0)); [|discriminate].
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
Proof. intro H; unfold memory_diagnostic_bytes; rewrite H; reflexivity. Qed.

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
