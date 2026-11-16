(* SPDX-License-Identifier: BSD-3-Clause
   Measured list-to-array conversion. Count list-node inspections and writes;
   charge requested initialization slots separately. Primitive allocation and
   scalar/bit costs retain their explicit runtime model. *)
From Stdlib Require Import List Arith Bool Lia PArray.
From WcetProof Require Import CountArray.
Record array_construction_work := ArrayConstructionWork {
 construction_list_nodes : nat;
 construction_writes : nat;
 construction_requested_slots : nat
}.
Fixpoint construction_length {A} (xs:list A) : nat*nat :=
 match xs with nil=>(0,1) |cons _ rest=>
 let '(size,work):=construction_length rest in (S size,S work) end.
Lemma construction_length_exact A (xs:list A) :
 construction_length xs=(List.length xs,S(List.length xs)).
Proof. induction xs; cbn; [reflexivity|now rewrite IHxs]. Qed.
Fixpoint construction_fill {A} (xs:list A) index
 (array:PArray.array@{count_array_universe} A) : PArray.array@{count_array_universe} A * (nat*nat) :=
 match xs with
 |nil=>(array,(1,0))
 |cons value rest=>
   let '(next,(nodes,writes)):=construction_fill rest (S index) (count_array_set array index value) in
   (next,(S nodes,S writes))
 end.
Lemma construction_fill_exact A (xs:list A) index array :
 construction_fill xs index array=(count_array_fill xs index array,(S(List.length xs),List.length xs)).
Proof.
 revert index array; induction xs; intros; cbn; [reflexivity|now rewrite IHxs].
Qed.
Definition count_array_of_list_work {A} (default:A) (xs:list A) :=
 let '(size,length_work):=construction_length xs in
 if count_array_dimension_ok size then
 let array:=PArray.make (count_array_index size) default in
 if Nat.eqb(count_array_length array)size then
 let '(next,(fill_work,writes)):=construction_fill xs 0 array in
 (Some next,ArrayConstructionWork (length_work+fill_work) writes size)
 else (None,ArrayConstructionWork length_work 0 size)
 else (None,ArrayConstructionWork length_work 0 0).
Theorem count_array_of_list_work_refines A (default:A) xs :
 fst(count_array_of_list_work default xs)=count_array_of_list default xs.
Proof.
 unfold count_array_of_list_work,count_array_of_list; rewrite construction_length_exact.
 destruct(count_array_dimension_ok(List.length xs));[|reflexivity].
 destruct(Nat.eqb _ _);[|reflexivity].
 now rewrite construction_fill_exact.
Qed.
Theorem count_array_of_list_work_bounds A (default:A) xs :
 let work:=snd(count_array_of_list_work default xs) in
 construction_list_nodes work<=2*List.length xs+2 /\
 construction_writes work<=List.length xs /\
 construction_requested_slots work<=List.length xs.
Proof.
 unfold count_array_of_list_work; rewrite construction_length_exact.
 destruct(count_array_dimension_ok(List.length xs));[|cbn;lia].
 destruct(Nat.eqb _ _);[rewrite construction_fill_exact|];cbn;lia.
Qed.
Theorem count_array_of_list_work_success A (default:A) xs array :
 fst(count_array_of_list_work default xs)=Some array ->
 snd(count_array_of_list_work default xs)=
 ArrayConstructionWork (2*List.length xs+2) (List.length xs) (List.length xs).
Proof.
 unfold count_array_of_list_work; rewrite construction_length_exact.
 destruct(count_array_dimension_ok(List.length xs));[|discriminate].
 destruct(Nat.eqb _ _);[|discriminate].
 rewrite construction_fill_exact;cbn;intro H;f_equal;lia.
Qed.
Definition construction_zero := ArrayConstructionWork 0 0 0.
Definition construction_add a b := ArrayConstructionWork
 (construction_list_nodes a+construction_list_nodes b)
 (construction_writes a+construction_writes b)
 (construction_requested_slots a+construction_requested_slots b).
Fixpoint construction_map {A B} (f:A->B) (xs:list A) : list B*nat :=
 match xs with nil=>(nil,1) |cons x rest=>
 let '(ys,work):=construction_map f rest in (cons(f x)ys,S work) end.
Lemma construction_map_exact A B (f:A->B) xs :
 construction_map f xs=(map f xs,S(List.length xs)).
Proof. induction xs;cbn;[reflexivity|now rewrite IHxs]. Qed.
