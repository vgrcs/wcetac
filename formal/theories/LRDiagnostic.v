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
Definition cfg_lr_diagnostic_input input theta rho :=
 CfgFiniteInput (cfg_input_code input)
 (LocalMachineParameters (local_machine_capacity(cfg_input_parameters input)) (lr_label_delay theta rho 1))
 (cfg_input_exit input) (cfg_input_region input).
Definition memory_lr_diagnostic_input input theta rho :=
 MemoryFiniteInput (memory_input_code input)
 (LocalMachineParameters (local_machine_capacity(memory_input_parameters input)) (lr_label_delay theta rho 1))
 (memory_input_exit input) (memory_input_region input) (memory_input_address_budget input).
Definition cfg_lr_diagnostic_finite input theta rho certificate :=
 match cfg_lr_check_finite input theta rho certificate with
 | Some bound=>LRAccepted bound
 | None=>match cfg_diagnostic_finite (cfg_lr_diagnostic_input input theta rho) certificate with
 | CfgInvalidEvidence part=>LRInvalidEvidence part
 | CfgUnknown part=>LRUnknown part
 | CfgAccepted _=>LRUnknown CfgInput end end.
Definition memory_lr_diagnostic_finite input theta rho certificate :=
 match memory_lr_check_finite input theta rho certificate with
 | Some bound=>LRAccepted bound
 | None=>match memory_diagnostic_finite (memory_lr_diagnostic_input input theta rho) certificate with
 | MemoryInvalidEvidence part=>LRInvalidEvidence part
 | MemoryUnknown part=>LRUnknown part
 | MemoryAccepted _=>LRUnknown CfgInput end end.

Lemma cfg_lr_diagnostic_finite_refines input theta rho certificate bound :
 cfg_lr_diagnostic_finite input theta rho certificate=LRAccepted bound ->
 cfg_lr_check_finite input theta rho certificate=Some bound.
Proof.
 unfold cfg_lr_diagnostic_finite.
 destruct (cfg_lr_check_finite input theta rho certificate); [intro H; inversion H; reflexivity|].
 destruct (cfg_diagnostic_finite _ _); discriminate.
Qed.
Definition cfg_lr_diagnostic_bytes limits program_bytes model_bytes certificate_bytes :=
 if collecting_documents_within limits program_bytes model_bytes certificate_bytes then
 match cfg_lr_decode_inputs program_bytes model_bytes,cfg_lr_decode_packet certificate_bytes with
 |NumericInputInvalid,_|_,NumericInputInvalid=>LRInvalidEvidence CfgEncoding
 |NumericInputUnsupported,_|_,NumericInputUnsupported=>LRUnknown CfgInput
 |NumericInputDecoded(input,(theta,rho)),NumericInputDecoded packet=>
 if cfg_work_within limits (cfg_packet_certificate packet) then
 if cfg_packet_bound program_bytes model_bytes packet then
 cfg_lr_diagnostic_finite input theta rho (cfg_packet_certificate packet)
 else LRInvalidEvidence CfgIdentity
 else LRUnknown CfgWorkLimit
 end else LRUnknown CfgDocumentLimit.
Theorem cfg_lr_diagnostic_bytes_refines limits program_bytes model_bytes certificate_bytes bound :
 cfg_lr_diagnostic_bytes limits program_bytes model_bytes certificate_bytes=LRAccepted bound ->
 cfg_lr_check_bound_bytes program_bytes model_bytes certificate_bytes=Some bound.
Proof.
 unfold cfg_lr_diagnostic_bytes,cfg_lr_check_bound_bytes.
 destruct (collecting_documents_within limits program_bytes model_bytes certificate_bytes); [|discriminate].
 destruct (cfg_lr_decode_inputs program_bytes model_bytes) as [[input [theta rho]]| |];
 destruct (cfg_lr_decode_packet certificate_bytes) as [packet| |]; try discriminate.
 destruct (cfg_work_within limits (cfg_packet_certificate packet)); [|discriminate].
 destruct (cfg_packet_bound program_bytes model_bytes packet); [|discriminate].
 apply cfg_lr_diagnostic_finite_refines.
Qed.

Lemma memory_lr_diagnostic_finite_refines input theta rho certificate bound :
 memory_lr_diagnostic_finite input theta rho certificate=LRAccepted bound ->
 memory_lr_check_finite input theta rho certificate=Some bound.
Proof.
 unfold memory_lr_diagnostic_finite.
 destruct (memory_lr_check_finite input theta rho certificate); [intro H; inversion H; reflexivity|].
 destruct (memory_diagnostic_finite _ _); discriminate.
Qed.
Definition memory_lr_diagnostic_bytes limits program_bytes model_bytes certificate_bytes :=
 if collecting_documents_within limits program_bytes model_bytes certificate_bytes then
 match memory_lr_decode_inputs program_bytes model_bytes,memory_lr_decode_packet certificate_bytes with
 |NumericInputInvalid,_|_,NumericInputInvalid=>LRInvalidEvidence CfgEncoding
 |NumericInputUnsupported,_|_,NumericInputUnsupported=>LRUnknown CfgInput
 |NumericInputDecoded(input,(theta,rho)),NumericInputDecoded packet=>
 if memory_work_within limits (memory_packet_certificate packet) then
 if memory_packet_bound program_bytes model_bytes packet then
 memory_lr_diagnostic_finite input theta rho (memory_packet_certificate packet)
 else LRInvalidEvidence CfgIdentity
 else LRUnknown CfgWorkLimit
 end else LRUnknown CfgDocumentLimit.
Theorem memory_lr_diagnostic_bytes_refines limits program_bytes model_bytes certificate_bytes bound :
 memory_lr_diagnostic_bytes limits program_bytes model_bytes certificate_bytes=LRAccepted bound ->
 memory_lr_check_bound_bytes program_bytes model_bytes certificate_bytes=Some bound.
Proof.
 unfold memory_lr_diagnostic_bytes,memory_lr_check_bound_bytes.
 destruct (collecting_documents_within limits program_bytes model_bytes certificate_bytes); [|discriminate].
 destruct (memory_lr_decode_inputs program_bytes model_bytes) as [[input [theta rho]]| |];
 destruct (memory_lr_decode_packet certificate_bytes) as [packet| |]; try discriminate.
 destruct (memory_work_within limits (memory_packet_certificate packet)); [|discriminate].
 destruct (memory_packet_bound program_bytes model_bytes packet); [|discriminate].
 apply memory_lr_diagnostic_finite_refines.
Qed.
