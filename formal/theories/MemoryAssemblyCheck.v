(* SPDX-License-Identifier: BSD-3-Clause; source-derived memory checking. *)
From Stdlib Require Import List String Bool ZArith QArith.
From WcetProof Require Import Wire NumericInputWire CollectingBudget MemoryPipelineBudget
 CfgComponentResult MemoryPipelineFinite MemoryPipelineInputWire MemoryPipelineBoundWire MemoryPipelineDiagnostic
 MemoryAssemblyInput CfgLRFinite LRInputWire LRBoundWire LRDiagnostic.
Import ListNotations.
Definition memory_source_packet_bound input model packet :=
 match wire_integers(wire_words model [])with
 |Some tokens=>wire_integer_list_equal
 (memory_program_tokens(memory_input_exit input)(memory_input_code input))(memory_packet_program packet) &&
 wire_integer_list_equal tokens(memory_packet_model packet)
 |None=>false end.
Definition memory_source_diagnostic_bytes limits source model certificate :=
 if collecting_documents_within limits source model certificate then
 match memory_source_decode_inputs source model,memory_decode_packet certificate with
 |NumericInputInvalid,_|_,NumericInputInvalid=>MemoryInvalidEvidence CfgEncoding
 |NumericInputUnsupported,_|_,NumericInputUnsupported=>MemoryUnknown CfgInput
 |NumericInputDecoded input,NumericInputDecoded packet=>
 if memory_work_within limits(memory_packet_certificate packet)then
 if memory_source_packet_bound input model packet then
 memory_diagnostic_finite input(memory_packet_certificate packet)
 else MemoryInvalidEvidence CfgIdentity else MemoryUnknown CfgWorkLimit end
 else MemoryUnknown CfgDocumentLimit.
Definition memory_source_lr_diagnostic_bytes limits source model certificate :=
 if collecting_documents_within limits source model certificate then
 match memory_source_lr_decode_inputs source model,memory_lr_decode_packet certificate with
 |NumericInputInvalid,_|_,NumericInputInvalid=>LRInvalidEvidence CfgEncoding
 |NumericInputUnsupported,_|_,NumericInputUnsupported=>LRUnknown CfgInput
 |NumericInputDecoded(input,(theta,rho)),NumericInputDecoded packet=>
 if memory_work_within limits(memory_packet_certificate packet)then
 if memory_source_packet_bound input model packet then
 memory_lr_diagnostic_finite input theta rho(memory_packet_certificate packet)
 else LRInvalidEvidence CfgIdentity else LRUnknown CfgWorkLimit end
 else LRUnknown CfgDocumentLimit.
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
 unfold memory_source_diagnostic_bytes.
 destruct(collecting_documents_within limits source model certificate);try discriminate.
 destruct(memory_source_decode_inputs source model)as[input| |]eqn:Hi;
 destruct(memory_decode_packet certificate)as[packet| |]eqn:Hp;try discriminate.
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
 unfold memory_source_lr_diagnostic_bytes.
 destruct(collecting_documents_within limits source model certificate);try discriminate.
 destruct(memory_source_lr_decode_inputs source model)as[[input[theta rho]]| |]eqn:Hi;
 destruct(memory_lr_decode_packet certificate)as[packet| |]eqn:Hp;try discriminate.
 destruct(memory_work_within limits(memory_packet_certificate packet));try discriminate.
 destruct(memory_source_packet_bound input model packet)eqn:Hb;try discriminate.
 intro H;apply memory_lr_diagnostic_finite_refines in H.
 exists input,theta,rho,packet;split;[reflexivity|];split;[reflexivity|];split.
 - eapply memory_source_lr_decode_meaning;exact Hi.
 - auto.
Qed.
