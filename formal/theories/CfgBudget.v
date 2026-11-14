(* SPDX-License-Identifier: BSD-3-Clause
   Resource guards for the CFG byte route. Structural evidence size is a budget
   measure, not a claimed execution-time or arithmetic-bit complexity bound. *)
From Stdlib Require Import List String Bool Arith Lia QArith.
From WcetProof Require Import CollectingBudget Flow NumericInputWire CfgFiniteCertificate CfgBoundWire CfgInputWire.
Local Open Scope nat_scope.
Definition cfg_structural_size certificate :=
 let graph:=cfg_certificate_flow certificate in let witness:=cfg_certificate_lp certificate in
 List.length (cfg_certificate_annotations certificate)+
 List.length (cfg_certificate_coverage certificate)+collecting_rows_size (cfg_certificate_coverage certificate)+
 List.length (cfg_certificate_dimensions certificate)+collecting_rows_size (cfg_certificate_dimensions certificate)+
 List.length (cfg_certificate_projection certificate)+
 List.length (cfg_certificate_value_rows certificate)+
 List.length (cfg_certificate_value_coverage certificate)+collecting_rows_size (cfg_certificate_value_coverage certificate)+
 List.length (cfg_certificate_sites certificate)+List.length (cfg_certificate_terms certificate)+
 List.length (cfg_certificate_offsets certificate)+List.length (cfg_certificate_ranks certificate)+
 flow_vertices graph+flow_size graph+
 List.length (flow_columns witness)+List.length (flow_primal witness)+
 List.length (flow_potential witness)+List.length (flow_lower witness)+List.length (flow_upper witness).
Definition cfg_work_within limits certificate :=
 Nat.leb (cfg_structural_size certificate) (collecting_obligation_limit limits).
Theorem cfg_work_within_spec limits certificate : cfg_work_within limits certificate=true ->
 cfg_structural_size certificate<=collecting_obligation_limit limits.
Proof. apply Nat.leb_le. Qed.
Theorem cfg_work_bounds_dimensions limits certificate : cfg_work_within limits certificate=true ->
 List.length (cfg_certificate_annotations certificate)<=collecting_obligation_limit limits /\
 List.length (cfg_certificate_value_rows certificate)<=collecting_obligation_limit limits /\
 flow_vertices (cfg_certificate_flow certificate)<=collecting_obligation_limit limits /\
 flow_size (cfg_certificate_flow certificate)<=collecting_obligation_limit limits.
Proof. intro H; apply cfg_work_within_spec in H; unfold cfg_structural_size in H; lia. Qed.
(* Status classification is supplied by the diagnostic consumer, not inferred
   from this optional-bound development adapter. *)
Definition cfg_check_budgeted_bytes limits program_bytes model_bytes certificate_bytes : option Q :=
 if collecting_documents_within limits program_bytes model_bytes certificate_bytes then
 match cfg_decode_inputs program_bytes model_bytes,cfg_decode_packet certificate_bytes with
 | NumericInputDecoded input,NumericInputDecoded packet=>
 if cfg_work_within limits (cfg_packet_certificate packet) then
 if cfg_packet_bound program_bytes model_bytes packet then cfg_check_finite input (cfg_packet_certificate packet) else None
 else None
 | _,_=>None end else None.
Theorem cfg_budgeted_refines limits program_bytes model_bytes certificate_bytes bound :
 cfg_check_budgeted_bytes limits program_bytes model_bytes certificate_bytes=Some bound ->
 collecting_documents_within limits program_bytes model_bytes certificate_bytes=true /\
 cfg_check_bound_bytes program_bytes model_bytes certificate_bytes=Some bound.
Proof.
 unfold cfg_check_budgeted_bytes,cfg_check_bound_bytes.
 destruct (collecting_documents_within limits program_bytes model_bytes certificate_bytes) eqn:Hd; [|discriminate].
 destruct (cfg_decode_inputs program_bytes model_bytes) as [input| |];
 destruct (cfg_decode_packet certificate_bytes) as [packet| |]; try discriminate.
 destruct (cfg_work_within limits (cfg_packet_certificate packet)); [|discriminate].
 intro H; auto.
Qed.
Theorem cfg_budgeted_work_checked limits program_bytes model_bytes certificate_bytes bound :
 cfg_check_budgeted_bytes limits program_bytes model_bytes certificate_bytes=Some bound ->
 exists packet,cfg_decode_packet certificate_bytes=NumericInputDecoded packet /\
 cfg_work_within limits (cfg_packet_certificate packet)=true.
Proof.
 unfold cfg_check_budgeted_bytes.
 destruct (collecting_documents_within limits program_bytes model_bytes certificate_bytes); [|discriminate].
 destruct (cfg_decode_inputs program_bytes model_bytes);
 destruct (cfg_decode_packet certificate_bytes) as [packet| |] eqn:Hp; try discriminate.
 destruct (cfg_work_within limits (cfg_packet_certificate packet)) eqn:Hw; [|discriminate].
 intro; exists packet; auto.
Qed.
Theorem cfg_document_budget_exhausted limits program_bytes model_bytes certificate_bytes :
 collecting_documents_within limits program_bytes model_bytes certificate_bytes=false ->
 cfg_check_budgeted_bytes limits program_bytes model_bytes certificate_bytes=None.
Proof. intro H; unfold cfg_check_budgeted_bytes; rewrite H; reflexivity. Qed.
