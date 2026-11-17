(* SPDX-License-Identifier: BSD-3-Clause
   Compose measured packet-token checking with byte transport. *)
From Stdlib Require Import List String ZArith Arith Lia.
From WcetProof Require Import Wire NumericInputWire WireDecodeWork WireIntegerWork
 WireWordWork WireWordTailWork WireDocumentWork.
Local Open Scope nat_scope.
Definition packet_transport_work convert input :=
 let words:=wire_words_tail_work input in
 let integers:=wire_integers_work convert (fst words) in
 (fst integers,snd words+snd integers).
Lemma packet_transport_work_reference convert input :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(packet_transport_work convert input)=wire_integers(wire_words input nil).
Proof.
 intro H; unfold packet_transport_work; cbn [fst].
 rewrite wire_integers_work_reference by exact H; now rewrite wire_words_tail_work_reference.
Qed.
Lemma packet_transport_work_linear convert input :
 snd(packet_transport_work convert input)<=6*String.length input+2+wire_conversion_work convert(wire_words input nil).
Proof.
 unfold packet_transport_work; cbn [snd]; rewrite wire_integers_work_exact,wire_words_tail_work_reference.
 pose proof(wire_words_tail_work_bound input); pose proof(wire_word_count_bound input nil); cbn in H0; lia.
Qed.
Definition packet_decode_work {A} (decode:list Z->numeric_input_result A*nat) convert input :=
 let decoded:=packet_transport_work convert input in
 match fst decoded with
 | None=>(NumericInputInvalid,S(snd decoded))
 | Some tokens=>let packet:=decode tokens in (fst packet,S(snd decoded+snd packet))
 end.
Theorem packet_decode_work_reference A (decode:list Z->numeric_input_result A*nat) reference convert input :
 (forall tokens,fst(decode tokens)=reference tokens) ->
 (forall word,fst(convert word)=wire_integer word) ->
 fst(packet_decode_work decode convert input)=
 match wire_integers(wire_words input nil) with Some tokens=>reference tokens |None=>NumericInputInvalid end.
Proof.
 intros Hd Hc; unfold packet_decode_work; rewrite <- (packet_transport_work_reference convert input Hc).
 destruct (packet_transport_work convert input) as [[tokens|] work]; cbn [fst snd]; [apply Hd|reflexivity].
Qed.
Theorem packet_decode_work_bound A (decode:list Z->numeric_input_result A*nat) rate overhead convert input :
 (forall tokens,snd(decode tokens)<=rate*List.length tokens+overhead) ->
 snd(packet_decode_work decode convert input)<=
 (rate+6)*String.length input+overhead+3+wire_conversion_work convert(wire_words input nil).
Proof.
 intro H; pose proof (packet_transport_work_linear convert input) as B.
 pose proof (wire_word_count_bound input nil) as W.
 unfold packet_decode_work; destruct (packet_transport_work convert input) as [[tokens|] work] eqn:E.
 - assert (L:List.length tokens<=String.length input).
   { assert (V:fst(wire_integers_work convert(wire_words input nil))=Some tokens).
     { unfold packet_transport_work in E; cbn [fst snd] in E; rewrite wire_words_tail_work_reference in E; now inversion E. }
     pose proof (document_integer_length convert _ _ V); cbn in W; lia. }
   specialize (H tokens); cbn [fst snd] in *; nia.
 - cbn [fst snd] in *; nia.
Qed.
Print Assumptions packet_decode_work_reference.
Print Assumptions packet_decode_work_bound.
