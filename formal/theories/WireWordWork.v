(* SPDX-License-Identifier: BSD-3-Clause
   Structural work of the whitespace tokenizer with tail-recursive reversal. Units count input
   constructors and list-node visits during length, reversal and conversion.
   Each whitespace test has fixed cost; decimal arithmetic is separate.
   The measured implementation computes length to expose its counter, so this
   extra pass is included rather than silently ignored. *)
From Stdlib Require Import List String Ascii Arith Lia.
From WcetProof Require Import Wire.
Import ListNotations.
Local Open Scope nat_scope.

Fixpoint wire_words_legacy (input : string) (current : list ascii) : list string :=
  match input with
  | EmptyString => match current with
      | [] => [] | _ => [string_of_list_ascii (rev current)] end
  | String c rest =>
      if wire_space c then
        match current with
        | [] => wire_words_legacy rest []
        | _ => string_of_list_ascii (rev current) :: wire_words_legacy rest []
        end
      else wire_words_legacy rest (c :: current)
  end.

Theorem wire_words_preserves_legacy input current :
 wire_words input current = wire_words_legacy input current.
Proof.
 revert current; induction input as [|c rest IH]; intro current.
 - destruct current; cbn [wire_words wire_words_legacy]; [reflexivity|now rewrite <-rev_alt].
 - cbn [wire_words wire_words_legacy]. destruct (wire_space c).
   + destruct current; [apply IH|]. rewrite <-rev_alt,IH; reflexivity.
   + apply IH.
Qed.

Fixpoint wire_words_work (input:string) (current:list ascii) : list string * nat :=
 match input with
 | EmptyString => match current with
   | [] => ([],1)
   | _ => ([string_of_list_ascii (rev_append current [])],S (3 * List.length current))
   end
 | String c rest =>
   if wire_space c then
     let result := wire_words_work rest [] in
     match current with
     | [] => (fst result,S (snd result))
     | _ => (string_of_list_ascii (rev_append current []) :: fst result,
             S (3 * List.length current + snd result))
     end
   else let result := wire_words_work rest (c::current) in
     (fst result,S (snd result))
 end.

Theorem wire_words_work_reference input current :
 fst (wire_words_work input current) = wire_words input current.
Proof.
 revert current; induction input as [|c rest IH]; intro current.
 - destruct current; reflexivity.
 - cbn [wire_words_work wire_words]. destruct (wire_space c).
   + destruct current; cbn [fst]; [apply IH|].
     rewrite IH; reflexivity.
   + cbn [fst]; apply IH.
Qed.

Theorem wire_words_work_linear input current :
 snd (wire_words_work input current) <=
 4 * String.length input + 3 * List.length current + 1.
Proof.
 revert current; induction input as [|c rest IH]; intro current.
 - destruct current; cbn [wire_words_work String.length List.length snd]; lia.
 - cbn [wire_words_work String.length]. destruct (wire_space c).
   + specialize (IH []). destruct current; cbn [snd List.length] in *; lia.
   + specialize (IH (c::current)); cbn [snd List.length] in *; lia.
Qed.

Theorem wire_words_work_empty_linear input :
 snd (wire_words_work input []) <= 4 * String.length input + 1.
Proof. pose proof (wire_words_work_linear input []); cbn [List.length] in H; lia. Qed.

Print Assumptions wire_words_work_reference.
Print Assumptions wire_words_work_linear.
Print Assumptions wire_words_work_empty_linear.

Print Assumptions wire_words_preserves_legacy.
