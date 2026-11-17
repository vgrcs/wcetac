(* SPDX-License-Identifier: BSD-3-Clause
   Tail-recursive measured tokenizer: certificate length must not become call
   stack depth merely because work counters are enabled. *)
From Stdlib Require Import List String Ascii Arith Lia.
From WcetProof Require Import Wire WireWordWork WireDecodeWork.
Import ListNotations.
Local Open Scope nat_scope.
Fixpoint wire_words_tail_acc (input:string) (current:list ascii) (done:list string) (spent:nat)
 : list string*nat :=
 match input with
 | EmptyString => match current with
   | [] => (rev_append done [],spent+1+List.length done)
   | _ => (rev_append done [string_of_list_ascii(rev_append current [])],
           spent+S(3*List.length current)+List.length done+1)
   end
 | String c rest => if wire_space c then
   match current with
   | [] => wire_words_tail_acc rest [] done (S spent)
   | _ => wire_words_tail_acc rest []
       (string_of_list_ascii(rev_append current [])::done) (spent+S(3*List.length current))
   end
   else wire_words_tail_acc rest (c::current) done (S spent)
 end.
Theorem wire_words_tail_acc_reference input current done spent :
 wire_words_tail_acc input current done spent =
 (rev_append done (fst(wire_words_work input current)),
  spent+snd(wire_words_work input current)+List.length done+List.length(fst(wire_words_work input current))).
Proof.
 revert current done spent; induction input as [|c rest IH]; intros current done spent.
 - destruct current; cbn [wire_words_tail_acc wire_words_work fst snd List.length]; f_equal; lia.
 - cbn [wire_words_tail_acc wire_words_work]; destruct (wire_space c).
   + destruct current as [|x xs].
     * rewrite IH; cbn [fst snd]; f_equal; lia.
     * rewrite IH; cbn [fst snd rev_append List.length]; f_equal; lia.
   + rewrite IH; cbn [fst snd]; f_equal; lia.
Qed.
Definition wire_words_tail_work input := wire_words_tail_acc input [] [] 0.
Theorem wire_words_tail_work_reference input : fst(wire_words_tail_work input)=wire_words input [].
Proof. unfold wire_words_tail_work; rewrite wire_words_tail_acc_reference; cbn [fst rev_append]; apply wire_words_work_reference. Qed.
Theorem wire_words_tail_work_bound input : snd(wire_words_tail_work input)<=5*String.length input+1.
Proof.
 unfold wire_words_tail_work; rewrite wire_words_tail_acc_reference; cbn [snd List.length].
 pose proof(wire_words_work_empty_linear input) as H.
 rewrite wire_words_work_reference.
 pose proof(wire_word_count_bound input []) as W; cbn in W; lia.
Qed.
Print Assumptions wire_words_tail_work_reference.
Print Assumptions wire_words_tail_work_bound.
