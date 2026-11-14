(* SPDX-License-Identifier: BSD-3-Clause
   Resource guards for the CFG byte route. Structural evidence size is a budget
   measure, not a claimed execution-time or arithmetic-bit complexity bound. *)
From Stdlib Require Import List String Bool Arith Lia QArith.
From WcetProof Require Import CollectingBudget Flow NumericInputWire MemoryPipelineFinite MemoryPipelineBoundWire MemoryPipelineInputWire.
Local Open Scope nat_scope.
Definition memory_structural_size certificate :=
 let graph:=memory_certificate_flow certificate in let witness:=memory_certificate_lp certificate in
 List.length (memory_certificate_annotations certificate)+
 fold_right (fun a n=>List.length (snd (fst a))+n) 0 (memory_certificate_annotations certificate)+
 fold_right (fun a n=>List.length (snd a)+n) 0 (memory_certificate_value_rows certificate)+
 List.length (memory_certificate_coverage certificate)+collecting_rows_size (memory_certificate_coverage certificate)+
 List.length (memory_certificate_dimensions certificate)+collecting_rows_size (memory_certificate_dimensions certificate)+
 List.length (memory_certificate_projection certificate)+
 List.length (memory_certificate_value_rows certificate)+
 List.length (memory_certificate_value_coverage certificate)+collecting_rows_size (memory_certificate_value_coverage certificate)+
 List.length (memory_certificate_sites certificate)+List.length (memory_certificate_terms certificate)+
 List.length (memory_certificate_offsets certificate)+List.length (memory_certificate_ranks certificate)+
 flow_vertices graph+flow_size graph+
 List.length (flow_columns witness)+List.length (flow_primal witness)+
 List.length (flow_potential witness)+List.length (flow_lower witness)+List.length (flow_upper witness).
Definition memory_work_within limits certificate :=
 Nat.leb (memory_structural_size certificate) (collecting_obligation_limit limits).
Theorem memory_work_within_spec limits certificate : memory_work_within limits certificate=true ->
 memory_structural_size certificate<=collecting_obligation_limit limits.
Proof. apply Nat.leb_le. Qed.
Theorem memory_work_bounds_dimensions limits certificate : memory_work_within limits certificate=true ->
 List.length (memory_certificate_annotations certificate)<=collecting_obligation_limit limits /\
 List.length (memory_certificate_value_rows certificate)<=collecting_obligation_limit limits /\
 flow_vertices (memory_certificate_flow certificate)<=collecting_obligation_limit limits /\
 flow_size (memory_certificate_flow certificate)<=collecting_obligation_limit limits.
Proof. intro H; apply memory_work_within_spec in H; unfold memory_structural_size in H; lia. Qed.
(* Status classification is supplied by the diagnostic consumer, not inferred
   from this optional-bound development adapter. *)
Definition memory_check_budgeted_bytes limits program_bytes model_bytes certificate_bytes : option Q :=
 if collecting_documents_within limits program_bytes model_bytes certificate_bytes then
 match memory_decode_inputs program_bytes model_bytes,memory_decode_packet certificate_bytes with
 | NumericInputDecoded input,NumericInputDecoded packet=>
 if memory_work_within limits (memory_packet_certificate packet) then
 if memory_packet_bound program_bytes model_bytes packet then memory_check_finite input (memory_packet_certificate packet) else None
 else None
 | _,_=>None end else None.
Theorem memory_budgeted_refines limits program_bytes model_bytes certificate_bytes bound :
 memory_check_budgeted_bytes limits program_bytes model_bytes certificate_bytes=Some bound ->
 collecting_documents_within limits program_bytes model_bytes certificate_bytes=true /\
 memory_check_bound_bytes program_bytes model_bytes certificate_bytes=Some bound.
Proof.
 unfold memory_check_budgeted_bytes,memory_check_bound_bytes.
 destruct (collecting_documents_within limits program_bytes model_bytes certificate_bytes) eqn:Hd; [|discriminate].
 destruct (memory_decode_inputs program_bytes model_bytes) as [input| |];
 destruct (memory_decode_packet certificate_bytes) as [packet| |]; try discriminate.
 destruct (memory_work_within limits (memory_packet_certificate packet)); [|discriminate].
 intro H; auto.
Qed.
Theorem memory_budgeted_work_checked limits program_bytes model_bytes certificate_bytes bound :
 memory_check_budgeted_bytes limits program_bytes model_bytes certificate_bytes=Some bound ->
 exists packet,memory_decode_packet certificate_bytes=NumericInputDecoded packet /\
 memory_work_within limits (memory_packet_certificate packet)=true.
Proof.
 unfold memory_check_budgeted_bytes.
 destruct (collecting_documents_within limits program_bytes model_bytes certificate_bytes); [|discriminate].
 destruct (memory_decode_inputs program_bytes model_bytes);
 destruct (memory_decode_packet certificate_bytes) as [packet| |] eqn:Hp; try discriminate.
 destruct (memory_work_within limits (memory_packet_certificate packet)) eqn:Hw; [|discriminate].
 intro; exists packet; auto.
Qed.
Theorem memory_document_budget_exhausted limits program_bytes model_bytes certificate_bytes :
 collecting_documents_within limits program_bytes model_bytes certificate_bytes=false ->
 memory_check_budgeted_bytes limits program_bytes model_bytes certificate_bytes=None.
Proof. intro H; unfold memory_check_budgeted_bytes; rewrite H; reflexivity. Qed.
