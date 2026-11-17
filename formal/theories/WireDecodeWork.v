(* SPDX-License-Identifier: BSD-3-Clause
   Composition of tokenizer and integer-token traversal. Conversion costs are
   explicit parameters; this is not a decimal arithmetic bit-cost theorem. *)
From Stdlib Require Import List String Ascii Arith Lia.
From WcetProof Require Import Wire WireWordWork WireIntegerWork.
Import ListNotations.
Local Open Scope nat_scope.

Theorem wire_word_count_bound input current :
 List.length (wire_words input current) <=
 String.length input + match current with []=>0 | _=>1 end.
Proof.
 revert current; induction input as [|c rest IH]; intro current.
 - destruct current; reflexivity.
 - cbn [wire_words String.length]. destruct (wire_space c).
   + specialize (IH []); destruct current; cbn [List.length] in *; lia.
   + specialize (IH (c::current)); destruct current; cbn in *; lia.
Qed.
Definition wire_decode_work convert input :=
 let words := wire_words_work input [] in
 let integers := wire_integers_work convert (fst words) in
 (fst integers,snd words + snd integers).
Theorem wire_decode_work_reference convert input :
 (forall word, fst (convert word) = wire_integer word) ->
 fst (wire_decode_work convert input) = wire_integers (wire_words input []).
Proof.
 intro H; unfold wire_decode_work; cbn [fst].
 rewrite wire_integers_work_reference by exact H.
 now rewrite wire_words_work_reference.
Qed.
Theorem wire_decode_work_linear convert input :
 snd (wire_decode_work convert input) <=
 5 * String.length input + 2 + wire_conversion_work convert (wire_words input []).
Proof.
 unfold wire_decode_work; cbn [snd].
 rewrite wire_integers_work_exact,wire_words_work_reference.
 pose proof (wire_words_work_empty_linear input).
 pose proof (wire_word_count_bound input []). cbn in H0; lia.
Qed.
Theorem wire_decode_work_conversion_bound convert input budget :
 (forall word, In word (wire_words input []) -> snd (convert word) <= budget word) ->
 snd (wire_decode_work convert input) <=
 5 * String.length input + 2 +
 fold_right (fun word total => budget word + total) 0 (wire_words input []).
Proof.
 intro H; unfold wire_decode_work; cbn [snd].
 rewrite wire_words_work_reference.
 pose proof (wire_integers_work_bound convert budget (wire_words input []) H).
 pose proof (wire_words_work_empty_linear input).
 pose proof (wire_word_count_bound input []). cbn in H2; lia.
Qed.
(* Invocation units remain distinct from the actual cost of conversion. *)
Definition wire_decode_calls input := wire_decode_work (fun word => (wire_integer word,1)) input.
Theorem wire_decode_calls_linear input :
 snd (wire_decode_calls input) <= 6 * String.length input + 2.
Proof.
 unfold wire_decode_calls,wire_decode_work; cbn [snd].
 change (snd (wire_words_work input []) +
         snd (wire_integers_calls (fst (wire_words_work input []))) <= 6 * String.length input + 2).
 rewrite wire_integers_calls_exact,wire_words_work_reference.
 pose proof (wire_words_work_empty_linear input).
 pose proof (wire_word_count_bound input []). cbn in H0; lia.
Qed.
Print Assumptions wire_word_count_bound.
Print Assumptions wire_decode_work_reference.
Print Assumptions wire_decode_work_linear.
Print Assumptions wire_decode_work_conversion_bound.
Print Assumptions wire_decode_calls_linear.
