(* SPDX-License-Identifier: BSD-3-Clause
   Diagnostic byte interface; acceptance refines the existing budgeted route. *)
From Stdlib Require Import QArith.
From WcetProof Require Import CfgDiagnostic CfgComponentResult CfgBudget CollectingBudget
 NumericInputWire CfgInputWire CfgBoundWire.
Definition cfg_diagnostic_bytes limits program_bytes model_bytes certificate_bytes :=
 if collecting_documents_within limits program_bytes model_bytes certificate_bytes then
 match cfg_decode_inputs program_bytes model_bytes,cfg_decode_packet certificate_bytes with
 | NumericInputInvalid,_ | _,NumericInputInvalid=>CfgInvalidEvidence CfgEncoding
 | NumericInputUnsupported,_ | _,NumericInputUnsupported=>CfgUnknown CfgInput
 | NumericInputDecoded input,NumericInputDecoded packet=>
 if cfg_work_within limits (cfg_packet_certificate packet) then
 if cfg_packet_bound program_bytes model_bytes packet then
 cfg_diagnostic_finite input (cfg_packet_certificate packet)
 else CfgInvalidEvidence CfgIdentity
 else CfgUnknown CfgWorkLimit
 end else CfgUnknown CfgDocumentLimit.
Theorem cfg_diagnostic_bytes_refines limits program_bytes model_bytes certificate_bytes bound :
 cfg_diagnostic_bytes limits program_bytes model_bytes certificate_bytes=CfgAccepted bound ->
 cfg_check_budgeted_bytes limits program_bytes model_bytes certificate_bytes=Some bound.
Proof.
 unfold cfg_diagnostic_bytes,cfg_check_budgeted_bytes.
 destruct (collecting_documents_within limits program_bytes model_bytes certificate_bytes); [|discriminate].
 destruct (cfg_decode_inputs program_bytes model_bytes);
 destruct (cfg_decode_packet certificate_bytes); try discriminate.
 destruct (cfg_work_within limits (cfg_packet_certificate value0)); [|discriminate].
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
Proof. intro H; unfold cfg_diagnostic_bytes; rewrite H; reflexivity. Qed.
