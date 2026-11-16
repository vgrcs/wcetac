(* SPDX-License-Identifier: BSD-3-Clause
   Sparse signed-address lookup using Stdlib's binary positive-key map.
   The table preserves first-match list semantics, including duplicates.
   Lookup inspections depend on key bits, never the number of bindings. *)
From Stdlib Require Import List ZArith Bool Lia FMapPositive.
Import ListNotations.
Definition integer_key (key:Z) : positive :=
 match key with Z0=>xH | Zpos p=>xO p | Zneg p=>xI p end.
Lemma integer_key_injective x y : integer_key x=integer_key y -> x=y.
Proof. destruct x,y; cbn; congruence. Qed.

Fixpoint positive_lookup_work {A} (key:positive) (table:PositiveMap.t A)
 : option A * nat :=
 match table with
 | PositiveMap.Leaf _ => (None,1%nat)
 | PositiveMap.Node ltree value rtree =>
   match key with
   | xH => (value,1%nat)
   | xO rest => let '(result,work):=positive_lookup_work rest ltree in (result,S work)
   | xI rest => let '(result,work):=positive_lookup_work rest rtree in (result,S work)
   end
 end.
Lemma positive_lookup_work_refines A key (table:PositiveMap.t A) :
 fst(positive_lookup_work key table)=PositiveMap.find key table.
Proof.
 revert table; induction key; intros [|ltree value rtree]; cbn; try reflexivity;
 destruct (positive_lookup_work key _) as [result work] eqn:E;
 match type of E with positive_lookup_work _ ?t = _ => specialize (IHkey t) end;
 rewrite E in IHkey; exact IHkey.
Qed.
Lemma positive_lookup_work_bound A key (table:PositiveMap.t A) :
 (snd(positive_lookup_work key table)<=Pos.size_nat key)%nat.
Proof.
 revert table; induction key; intros [|ltree value rtree]; cbn; try lia;
 destruct (positive_lookup_work key _) as [result work] eqn:E;
 match type of E with positive_lookup_work _ ?t = _ => specialize (IHkey t) end;
 rewrite E in IHkey; cbn in IHkey |- *; lia.
Qed.
Definition integer_lookup_work {A} (table:PositiveMap.t A) key :=
 positive_lookup_work (integer_key key) table.
Definition integer_lookup {A} (table:PositiveMap.t A) key :=
 fst(integer_lookup_work table key).
(* One inspection and one persistent node allocation per encoded key bit. *)
Fixpoint positive_add_work {A} (key:positive) (value:A) (table:PositiveMap.t A)
 : PositiveMap.t A * nat :=
 match key,table with
 |xH,PositiveMap.Leaf _ => (PositiveMap.Node (PositiveMap.Leaf A) (Some value) (PositiveMap.Leaf A),1%nat)
 |xH,PositiveMap.Node ltree _ rtree => (PositiveMap.Node ltree (Some value) rtree,1%nat)
 |xO rest,PositiveMap.Leaf _ =>
   let '(next,work):=positive_add_work rest value (PositiveMap.Leaf A) in
   (PositiveMap.Node next None (PositiveMap.Leaf A),S work)
 |xO rest,PositiveMap.Node ltree current rtree =>
   let '(next,work):=positive_add_work rest value ltree in
   (PositiveMap.Node next current rtree,S work)
 |xI rest,PositiveMap.Leaf _ =>
   let '(next,work):=positive_add_work rest value (PositiveMap.Leaf A) in
   (PositiveMap.Node (PositiveMap.Leaf A) None next,S work)
 |xI rest,PositiveMap.Node ltree current rtree =>
   let '(next,work):=positive_add_work rest value rtree in
   (PositiveMap.Node ltree current next,S work)
 end.
Lemma positive_add_work_refines A key (value:A) table :
 fst(positive_add_work key value table)=PositiveMap.add key value table.
Proof.
 revert table; induction key; intros [|ltree current rtree]; cbn; try reflexivity;
 destruct(positive_add_work key value _)as[next work]eqn:E;
 match type of E with positive_add_work _ _ ?t = _ => specialize(IHkey t) end;
 rewrite E in IHkey; cbn in IHkey |- *; now rewrite IHkey.
Qed.
Lemma positive_add_work_exact A key (value:A) table :
 snd(positive_add_work key value table)=Pos.size_nat key.
Proof.
 revert table; induction key; intros [|ltree current rtree]; cbn; try reflexivity;
 destruct(positive_add_work key value _)as[next work]eqn:E;
 match type of E with positive_add_work _ _ ?t = _ => specialize(IHkey t) end;
 rewrite E in IHkey; cbn in IHkey |- *; now rewrite IHkey.
Qed.
Fixpoint integer_table_reference {A} (bindings:list(Z*A)) : PositiveMap.t A :=
 match bindings with
 | []=>PositiveMap.empty A
 | (key,value)::rest=>PositiveMap.add (integer_key key) value (integer_table_reference rest)
 end.
(* Work records list-node inspections plus the insertion-node inspections.
   Key encoding, scalar arithmetic and runtime allocation costs are separate. *)
Fixpoint integer_table_with_work {A} (bindings:list(Z*A)) : PositiveMap.t A * nat :=
 match bindings with
 |[] => (PositiveMap.empty A,1%nat)
 |(key,value)::rest =>
   let '(table,tail_work):=integer_table_with_work rest in
   let '(next,add_work):=positive_add_work (integer_key key) value table in
   (next,S(add_work+tail_work))
 end.
Definition integer_table {A} (bindings:list(Z*A)) := fst(integer_table_with_work bindings).
Theorem integer_table_work_refines A (bindings:list(Z*A)) :
 integer_table bindings=integer_table_reference bindings.
Proof.
 unfold integer_table; induction bindings as[|[key value]rest IH];[reflexivity|].
 cbn [integer_table_with_work integer_table_reference].
 destruct(integer_table_with_work rest)as[table tail_work]eqn:E.
 destruct(positive_add_work(integer_key key)value table)as[next add_work]eqn:F; cbn.
 cbn in IH; rewrite <-IH.
 pose proof(positive_add_work_refines A (integer_key key) value table)as H.
 rewrite F in H; exact H.
Qed.
Fixpoint integer_binding_bits {A} (bindings:list(Z*A)) : nat :=
 match bindings with []=>0%nat |(key,_)::rest=>
 (Pos.size_nat(integer_key key)+integer_binding_bits rest)%nat end.
Theorem integer_table_work_exact A (bindings:list(Z*A)) :
 snd(integer_table_with_work bindings)=S(List.length bindings+integer_binding_bits bindings).
Proof.
 induction bindings as[|[key value]rest IH];[reflexivity|].
 cbn [integer_table_with_work integer_binding_bits List.length].
 destruct(integer_table_with_work rest)as[table tail_work]eqn:E; cbn in IH.
 destruct(positive_add_work(integer_key key)value table)as[next add_work]eqn:F; cbn.
 pose proof(positive_add_work_exact A (integer_key key) value table)as H.
 rewrite F in H; cbn in H; lia.
Qed.
Fixpoint integer_list_lookup {A} (bindings:list(Z*A)) key : option A :=
 match bindings with
 | []=>None
 | (location,value)::rest=>if Z.eqb key location then Some value else integer_list_lookup rest key
 end.
Theorem integer_table_lookup A (bindings:list(Z*A)) key :
 integer_lookup (integer_table bindings) key=integer_list_lookup bindings key.
Proof.
 rewrite integer_table_work_refines.
 unfold integer_lookup,integer_lookup_work; rewrite positive_lookup_work_refines.
 induction bindings as [|[location value] rest IH]; cbn [integer_table_reference integer_list_lookup].
 - apply PositiveMap.gempty.
 - destruct (Z.eqb key location) eqn:E.
   + apply Z.eqb_eq in E; subst; apply PositiveMap.gss.
   + rewrite PositiveMap.gso; [exact IH|].
     intro H; apply integer_key_injective in H; apply Z.eqb_neq in E; contradiction.
Qed.
Theorem integer_lookup_work_bound A (table:PositiveMap.t A) key :
 (snd(integer_lookup_work table key)<=Pos.size_nat(integer_key key))%nat.
Proof. apply positive_lookup_work_bound. Qed.
