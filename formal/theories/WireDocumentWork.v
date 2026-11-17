(* SPDX-License-Identifier: BSD-3-Clause
   Generic document header/full-input checking and byte-cost composition. *)
From Stdlib Require Import List String ZArith Arith Lia.
From WcetProof Require Import Wire NumericInputWire WireParserWork WireParserComposition
 WireDecodeWork WireIntegerWork WireWordWork.
Local Open Scope nat_scope.
Definition document_tokens_work {A} magic (read_body:work_parser A) input :=
 match input with
 | actual::version::body => if Z.eqb actual magic then
   if Z.eqb version 1 then
     let parsed:=read_body body in
     (match fst parsed with Some(value,nil)=>NumericInputDecoded value | _=>NumericInputInvalid end,
      3+snd parsed)
   else (NumericInputUnsupported,3)
   else (NumericInputInvalid,3)
 | _ => (NumericInputInvalid,3)
 end.
Theorem document_tokens_work_bound A magic (read_body:work_parser A) rate overhead input :
 (forall tokens, parser_work_contract rate overhead tokens (read_body tokens)) ->
 snd (document_tokens_work magic read_body input) <= rate*List.length input+overhead+3.
Proof.
 intro H; destruct input as [|actual [|version body]]; try (cbn; lia).
 unfold document_tokens_work; destruct (Z.eqb actual magic); [|cbn; lia].
 destruct (Z.eqb version 1); [|cbn; lia].
 specialize (H body); destruct (read_body body) as [[[value rest]|] work];
 unfold parser_work_contract in H; cbn [fst snd List.length] in *; intuition nia.
Qed.
Definition document_decode_work {A} magic (read_body:work_parser A) convert input :=
 let decoded:=wire_decode_work convert input in
 match fst decoded with
 | None=>(NumericInputInvalid,S(snd decoded))
 | Some tokens=>let body:=document_tokens_work magic read_body tokens in
   (fst body,S(snd decoded+snd body))
 end.
Theorem document_decode_work_reference A magic (read_body:work_parser A) reference convert input :
 (forall tokens,fst(read_body tokens)=reference tokens) ->
 (forall word,fst(convert word)=wire_integer word) ->
 fst(document_decode_work magic read_body convert input)=numeric_decode_document magic reference input.
Proof.
 intros Hp Hc; unfold document_decode_work,numeric_decode_document.
 rewrite <- (wire_decode_work_reference convert input Hc).
 destruct (wire_decode_work convert input) as [[tokens|] work]; cbn [fst snd]; [|reflexivity].
 destruct tokens as [|actual [|version body]]; try reflexivity.
 unfold document_tokens_work; destruct (Z.eqb actual magic); [|reflexivity].
 destruct (Z.eqb version 1); [|reflexivity]. cbn [fst]; now rewrite Hp.
Qed.
Lemma document_integer_length convert words tokens :
 fst(wire_integers_work convert words)=Some tokens -> List.length tokens=List.length words.
Proof.
 revert tokens; induction words as [|word words IH]; intros tokens H; [inversion H; reflexivity|].
 cbn [wire_integers_work fst] in H.
 destruct (fst(convert word)); [|discriminate].
 destruct (fst(wire_integers_work convert words)) eqn:E; [|discriminate].
 inversion H; subst; cbn [List.length]; f_equal; now apply IH.
Qed.
Theorem document_decode_work_bound A magic (read_body:work_parser A) rate overhead convert input :
 (forall tokens,parser_work_contract rate overhead tokens(read_body tokens)) ->
 snd(document_decode_work magic read_body convert input) <=
 (rate+5)*String.length input+overhead+6+wire_conversion_work convert(wire_words input nil).
Proof.
 intro H; pose proof (wire_decode_work_linear convert input) as B.
 pose proof (wire_word_count_bound input nil) as W.
 unfold document_decode_work.
 destruct (wire_decode_work convert input) as [[tokens|] work] eqn:E.
 - assert (L:List.length tokens<=String.length input).
   { assert (V:fst(wire_integers_work convert(wire_words input nil))=Some tokens).
     { unfold wire_decode_work in E; cbn [fst snd] in E; rewrite wire_words_work_reference in E; now inversion E. }
     pose proof (document_integer_length convert _ _ V); cbn in W; lia. }
   pose proof (document_tokens_work_bound A magic read_body rate overhead tokens H).
   cbn [fst snd] in *; nia.
 - cbn [fst snd] in *; nia.
Qed.
Print Assumptions document_decode_work_reference.
Print Assumptions document_decode_work_bound.
