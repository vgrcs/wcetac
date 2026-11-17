(* SPDX-License-Identifier: BSD-3-Clause
   Query work is bounded by table height even for absent or arbitrarily large
   query keys. Integer bit-operation costs retain their separate model. *)
From Stdlib Require Import List ZArith Arith Lia FMapPositive.
From WcetProof Require Import IntegerLookup IntegerLookupWork.
Local Open Scope nat_scope.
Fixpoint lookup_height {A} (table:PositiveMap.t A) :=
 match table with
 |PositiveMap.Leaf _=>1
 |PositiveMap.Node ltree _ rtree=>S(Nat.max(lookup_height ltree)(lookup_height rtree)) end.
Lemma positive_lookup_height A (table:PositiveMap.t A) key :
 snd(positive_lookup_work key table)<=lookup_height table.
Proof.
 revert key;induction table as [|ltree IHleft value rtree IHright];intro key.
 - destruct key;reflexivity.
 - destruct key;cbn [positive_lookup_work lookup_height].
   + destruct(positive_lookup_work key rtree)as[result work]eqn:E.
     specialize(IHright key);rewrite E in IHright;cbn [snd] in *;lia.
   + destruct(positive_lookup_work key ltree)as[result work]eqn:E.
     specialize(IHleft key);rewrite E in IHleft;cbn [snd] in *;lia.
   + cbn [snd];lia.
Qed.
Lemma lookup_height_positive A (table:PositiveMap.t A) : 1<=lookup_height table.
Proof. destruct table;cbn;lia. Qed.
Lemma positive_add_height A key (value:A) table height :
 lookup_height table<=height -> S(Pos.size_nat key)<=height ->
 lookup_height(PositiveMap.add key value table)<=height.
Proof.
 revert table height;induction key;intros [|ltree current rtree] height Htable Hkey;
 cbn [PositiveMap.add lookup_height Pos.size_nat] in *.
 - destruct height;[lia|];apply le_n_S;apply Nat.max_lub;[lia|].
   apply IHkey;cbn;lia.
 - destruct height;[lia|];apply le_n_S;apply Nat.max_lub;[lia|].
   apply IHkey;lia.
 - destruct height;[lia|];apply le_n_S;apply Nat.max_lub;[|lia].
   apply IHkey;cbn;lia.
 - destruct height;[lia|];apply le_n_S;apply Nat.max_lub;[|lia].
   apply IHkey;lia.
 - lia.
 - lia.
Qed.
Theorem integer_table_height A (bindings:list(Z*A)) width :
 Forall(fun binding=>Pos.size_nat(integer_key(fst binding))<=width)bindings ->
 lookup_height(integer_table bindings)<=S width.
Proof.
 rewrite integer_table_work_refines;intro H.
 induction H as [|[key value] rest Hkey Hrest IH];cbn [integer_table_reference].
 - cbn [PositiveMap.empty lookup_height];lia.
 - apply positive_add_height;[exact IH|cbn [fst] in Hkey;lia].
Qed.
Theorem integer_lookup_table_width A (bindings:list(Z*A)) width key :
 Forall(fun binding=>Pos.size_nat(integer_key(fst binding))<=width)bindings ->
 snd(integer_lookup_work(integer_table bindings)key)<=S width.
Proof.
 intro H;eapply Nat.le_trans;[apply positive_lookup_height|].
 apply integer_table_height;exact H.
Qed.
Theorem integer_lookup_table_word32 A (bindings:list(Z*A)) key :
 Forall(fun binding=>(-4294967295<=fst binding<=4294967295)%Z)bindings ->
 snd(integer_lookup_work(integer_table bindings)key)<=34.
Proof.
 intro H;apply integer_lookup_table_width.
 eapply Forall_impl;[|exact H];intros binding Hb;apply integer_key_word32_width;exact Hb.
Qed.
Print Assumptions integer_lookup_table_width.
Print Assumptions integer_lookup_table_word32.

Definition lookup_query_work {A} (table:PositiveMap.t A) (queries:list Z) :=
 fold_right(fun query total=>snd(integer_lookup_work table query)+total) 0 queries.
Theorem lookup_query_work_width A (code:list(Z*A)) width queries :
 Forall(fun binding=>Pos.size_nat(integer_key(fst binding))<=width)code ->
 lookup_query_work(integer_table code)queries<=S width*List.length queries.
Proof.
 intro H;induction queries as [|query queries IH];[unfold lookup_query_work;cbn;lia|].
 unfold lookup_query_work in *;cbn [fold_right List.length].
 pose proof(integer_lookup_table_width _ _ width query H);lia.
Qed.
Fixpoint integer_binding_width {A} (bindings:list(Z*A)) :=
 match bindings with nil=>0|(key,_)::rest=>Nat.max(Pos.size_nat(integer_key key))(integer_binding_width rest)end.
Lemma integer_binding_width_covers A (bindings:list(Z*A)) :
 Forall(fun binding=>Pos.size_nat(integer_key(fst binding))<=integer_binding_width bindings)bindings.
Proof.
 induction bindings as [|[key value] rest IH];[constructor|].
 cbn [integer_binding_width];constructor;[cbn [fst];apply Nat.le_max_l|].
 eapply Forall_impl;[|exact IH];intros binding Hb;eapply Nat.le_trans;[exact Hb|apply Nat.le_max_r].
Qed.
Theorem integer_table_query_budget A (bindings:list(Z*A)) queries :
 snd(integer_table_with_work bindings)+lookup_query_work(integer_table bindings)queries<=
 1+List.length bindings+integer_binding_bits bindings+
 S(integer_binding_width bindings)*List.length queries.
Proof.
 rewrite integer_table_work_exact.
 pose proof(lookup_query_work_width A bindings (integer_binding_width bindings)queries
 (integer_binding_width_covers A bindings));lia.
Qed.
Print Assumptions integer_table_query_budget.
