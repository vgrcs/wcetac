(* SPDX-License-Identifier: BSD-3-Clause
   Composition bounds for counted sparse tables. Arbitrary keys retain the
   exact bit-sensitive bound; fixed-width corollaries state their premise. *)
From Stdlib Require Import List ZArith Lia.
From WcetProof Require Import IntegerLookup.
Lemma integer_binding_bits_uniform A (bindings:list(Z*A)) width :
 Forall(fun binding=>(Pos.size_nat(integer_key(fst binding))<=width)%nat)bindings ->
 (integer_binding_bits bindings<=width*List.length bindings)%nat.
Proof.
 intro H; induction H as[|[key value]rest Hkey Hrest IH]; cbn in *; lia.
Qed.
Theorem integer_table_work_uniform A (bindings:list(Z*A)) width :
 Forall(fun binding=>(Pos.size_nat(integer_key(fst binding))<=width)%nat)bindings ->
 (snd(integer_table_with_work bindings)<=1+(width+1)*List.length bindings)%nat.
Proof.
 intro H; rewrite integer_table_work_exact.
 pose proof(integer_binding_bits_uniform A bindings width H); nia.
Qed.
Lemma integer_key_word32_width key :
 (-4294967295<=key<=4294967295)%Z -> (Pos.size_nat(integer_key key)<=33)%nat.
Proof.
 destruct key as[|p|p]; cbn [integer_key]; intro H; [cbn;lia| |];
 assert(Hsize:(Pos.size_nat p<=32)%nat).
 - destruct(Pos.lt_total p 4294967295)as[Hlt|[Heq|Hgt]].
   + exact(Pos.size_nat_monotone _ _ Hlt).
   + subst; reflexivity.
   + apply Pos2Z.pos_lt_pos in Hgt; lia.
 - cbn [Pos.size_nat]; lia.
 - destruct(Pos.lt_total p 4294967295)as[Hlt|[Heq|Hgt]].
   + exact(Pos.size_nat_monotone _ _ Hlt).
   + subst; reflexivity.
   + apply Pos2Z.pos_lt_pos in Hgt; lia.
 - cbn [Pos.size_nat]; lia.
Qed.
Theorem integer_lookup_work_word32 A table key :
 (-4294967295<=key<=4294967295)%Z ->
 (@snd (option A) nat (integer_lookup_work table key)<=33)%nat.
Proof.
 intro H; pose proof(integer_lookup_work_bound A table key).
 pose proof(integer_key_word32_width key H); lia.
Qed.
