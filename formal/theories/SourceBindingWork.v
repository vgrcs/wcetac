(* SPDX-License-Identifier: BSD-3-Clause
   Exact identity binding of loaded assembly and independent model bytes.
   Source encoding cost belongs to F(source); comparison and model transport
   are measured here, with integer bit costs separate. *)
From Stdlib Require Import List String Arith Lia Bool ZArith.
From WcetProof Require Import Wire WireDecodeWork WireIntegerWork WireBindingWork
 WireConsumerBindingWork WireInputWork CfgInputWire MemoryPipelineInputWire
 CfgFiniteCertificate MemoryPipelineFinite CfgBoundWire MemoryPipelineBoundWire.
Local Open Scope nat_scope.
Definition source_binding_work convert program model claimed_program claimed_model :=
 let decoded:=wire_decode_work convert model in
 match fst decoded with
 |Some tokens=>let checked:=wire_bind_tokens_work program tokens claimed_program claimed_model in
 (fst checked,S(snd decoded+snd checked))
 |None=>(false,S(snd decoded)) end.
Theorem source_binding_work_reference convert program model claimed_program claimed_model :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(source_binding_work convert program model claimed_program claimed_model)=
 match wire_integers(wire_words model nil) with
 |Some tokens=>wire_integer_list_equal program claimed_program && wire_integer_list_equal tokens claimed_model
 |None=>false end.
Proof.
 intro H;unfold source_binding_work.
 rewrite <-(wire_decode_work_reference convert model H).
 destruct(wire_decode_work convert model) as [[tokens|] work];cbn [fst];[apply wire_bind_tokens_work_reference|reflexivity].
Qed.
Theorem source_binding_work_bound convert program model claimed_program claimed_model :
 snd(source_binding_work convert program model claimed_program claimed_model)<=
 7*String.length model+2*List.length program+6+
 wire_conversion_work convert(wire_words model nil).
Proof.
 pose proof(wire_decode_work_linear convert model) as H.
 unfold source_binding_work.
 destruct(wire_decode_work convert model) as [[tokens|] work] eqn:E;cbn [fst snd] in *;[|lia].
 pose proof(bind_decoded_length convert model tokens work E).
 pose proof(wire_bind_tokens_work_bound program tokens claimed_program claimed_model);lia.
Qed.
Definition cfg_source_binding_work input model packet :=
 source_binding_work input_conversion_invocation
 (cfg_program_tokens(cfg_input_exit input)(cfg_input_code input)) model
 (cfg_packet_program packet)(cfg_packet_model packet).
Definition memory_source_binding_work input model packet :=
 source_binding_work input_conversion_invocation
 (memory_program_tokens(memory_input_exit input)(memory_input_code input)) model
 (memory_packet_program packet)(memory_packet_model packet).
Print Assumptions source_binding_work_reference.
Print Assumptions source_binding_work_bound.
