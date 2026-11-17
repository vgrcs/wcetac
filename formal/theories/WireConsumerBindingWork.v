(* SPDX-License-Identifier: BSD-3-Clause
   Measured exact binding of independently supplied typed input bytes. *)
From Stdlib Require Import List String ZArith Arith Lia Bool.
From WcetProof Require Import Wire WireBindingWork WireDecodeWork WireDocumentWork
 WireIntegerWork WireWordWork WireInputWork CfgBoundWire MemoryPipelineBoundWire.
Local Open Scope nat_scope.
Definition bind_bytes_work convert program model claimed_program claimed_model :=
 let p:=wire_decode_work convert program in
 let m:=wire_decode_work convert model in
 let compared:=match fst p,fst m with
 |Some ps,Some ms=>wire_bind_tokens_work ps ms claimed_program claimed_model
 |_,_=>(false,0) end in
 (fst compared,S(snd p+snd m+snd compared)).
Theorem bind_bytes_work_reference convert program model claimed_program claimed_model :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(bind_bytes_work convert program model claimed_program claimed_model) =
 match wire_integers(wire_words program nil),wire_integers(wire_words model nil) with
 |Some ps,Some ms=>andb(wire_integer_list_equal ps claimed_program)(wire_integer_list_equal ms claimed_model)
 |_,_=>false end.
Proof.
 intro H; unfold bind_bytes_work.
 rewrite <- (wire_decode_work_reference convert program H), <- (wire_decode_work_reference convert model H).
 destruct (wire_decode_work convert program) as [[ps|] pw],(wire_decode_work convert model) as [[ms|] mw];
 cbn [fst snd]; try reflexivity; apply wire_bind_tokens_work_reference.
Qed.
Lemma bind_decoded_length convert input tokens work :
 wire_decode_work convert input=(Some tokens,work) -> List.length tokens<=String.length input.
Proof.
 intro E; pose proof(wire_word_count_bound input nil) as H.
 assert(V:fst(wire_integers_work convert(wire_words input nil))=Some tokens).
 { unfold wire_decode_work in E; cbn [fst snd] in E; rewrite wire_words_work_reference in E; now inversion E. }
 pose proof(document_integer_length convert _ _ V); cbn in H; lia.
Qed.
Theorem bind_bytes_work_bound convert program model claimed_program claimed_model :
 snd(bind_bytes_work convert program model claimed_program claimed_model)<=
 7*(String.length program+String.length model)+8+
 wire_conversion_work convert(wire_words program nil)+wire_conversion_work convert(wire_words model nil).
Proof.
 pose proof(wire_decode_work_linear convert program) as P.
 pose proof(wire_decode_work_linear convert model) as M.
 unfold bind_bytes_work.
 destruct (wire_decode_work convert program) as [[ps|] pw] eqn:Ep,
 (wire_decode_work convert model) as [[ms|] mw] eqn:Em; cbn [fst snd] in *; try lia.
 pose proof(bind_decoded_length convert program ps pw Ep).
 pose proof(bind_decoded_length convert model ms mw Em).
 pose proof(wire_bind_tokens_work_bound ps ms claimed_program claimed_model); lia.
Qed.
Definition cfg_packet_bound_work program model packet :=
 bind_bytes_work input_conversion_invocation program model (cfg_packet_program packet)(cfg_packet_model packet).
Definition memory_packet_bound_work program model packet :=
 bind_bytes_work input_conversion_invocation program model (memory_packet_program packet)(memory_packet_model packet).
Definition cfg_packet_bound_measured program model packet := fst(cfg_packet_bound_work program model packet).
Definition memory_packet_bound_measured program model packet := fst(memory_packet_bound_work program model packet).
Theorem cfg_packet_bound_measured_reference program model packet :
 cfg_packet_bound_measured program model packet=cfg_packet_bound program model packet.
Proof. apply bind_bytes_work_reference; reflexivity. Qed.
Theorem memory_packet_bound_measured_reference program model packet :
 memory_packet_bound_measured program model packet=memory_packet_bound program model packet.
Proof. apply bind_bytes_work_reference; reflexivity. Qed.
Print Assumptions bind_bytes_work_bound.
Print Assumptions cfg_packet_bound_measured_reference.
Print Assumptions memory_packet_bound_measured_reference.
