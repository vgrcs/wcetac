(* SPDX-License-Identifier: BSD-3-Clause
   Integer-token traversal with explicit conversion-cost parameters.
   The existing decoder evaluates the complete suffix even after an invalid
   token. This model preserves that behavior. It does not assert constant-time
   decimal conversion or bound its arithmetic bit complexity. *)
From Stdlib Require Import List String ZArith Arith Lia.
From WcetProof Require Import Wire.
Import ListNotations.
Local Open Scope nat_scope.

Fixpoint wire_integers_work (convert:string -> option Z * nat) (words:list string)
 : option (list Z) * nat :=
 match words with
 | [] => (Some [],1)
 | word::rest =>
   let local := convert word in
   let tail := wire_integers_work convert rest in
   (match fst local, fst tail with
    | Some x,Some xs => Some (x::xs) | _,_ => None end,
    S (snd local + snd tail))
 end.
Fixpoint wire_conversion_work (convert:string -> option Z * nat) (words:list string) :=
 match words with []=>0 | word::rest => snd (convert word) + wire_conversion_work convert rest end.

Theorem wire_integers_work_reference convert words :
 (forall word, fst (convert word) = wire_integer word) ->
 fst (wire_integers_work convert words) = wire_integers words.
Proof.
 intro H; induction words as [|word rest IH]; [reflexivity|].
 cbn [wire_integers_work wire_integers fst]. rewrite H,IH; reflexivity.
Qed.
Theorem wire_integers_work_exact convert words :
 snd (wire_integers_work convert words) =
 S (List.length words) + wire_conversion_work convert words.
Proof.
 induction words as [|word rest IH]; cbn [wire_integers_work wire_conversion_work List.length snd]; lia.
Qed.
Theorem wire_integers_work_bound convert budget words :
 (forall word, In word words -> snd (convert word) <= budget word) ->
 snd (wire_integers_work convert words) <=
 S (List.length words) + fold_right (fun word total => budget word + total) 0 words.
Proof.
 intro H; rewrite wire_integers_work_exact.
 assert (wire_conversion_work convert words <=
 fold_right (fun word total => budget word + total) 0 words).
 { induction words as [|word rest IH]; simpl; [lia|].
   assert (snd (convert word) <= budget word) by (apply H; now left).
   assert (wire_conversion_work convert rest <=
    fold_right (fun word total => budget word + total) 0 rest).
   { apply IH; intros; apply H; now right. } lia. }
 lia.
Qed.
(* One unit records a conversion invocation, not its internal cost. *)
Definition wire_integers_calls words :=
 wire_integers_work (fun word => (wire_integer word,1)) words.
Theorem wire_integers_calls_reference words :
 fst (wire_integers_calls words) = wire_integers words.
Proof. apply wire_integers_work_reference; reflexivity. Qed.
Theorem wire_integers_calls_exact words :
 snd (wire_integers_calls words) = 2 * List.length words + 1.
Proof.
 unfold wire_integers_calls; rewrite wire_integers_work_exact.
 assert (wire_conversion_work (fun word => (wire_integer word,1)) words = List.length words).
 { induction words; simpl; congruence. } rewrite H; lia.
Qed.
Print Assumptions wire_integers_work_reference.
Print Assumptions wire_integers_work_exact.
Print Assumptions wire_integers_work_bound.
Print Assumptions wire_integers_calls_reference.
Print Assumptions wire_integers_calls_exact.
