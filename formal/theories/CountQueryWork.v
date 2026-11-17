(* SPDX-License-Identifier: BSD-3-Clause
   Retain sparse-table query inspections alongside existing count-row work.
   Tables are constructed once, outside query closures. *)
From Stdlib Require Import List ZArith Arith Lia.
From WcetProof Require Import IntegerLookup IntegerLookupHeight PotentialLookup
 CountListWork CountLookupPreparation ArrayConstructionWork.
Local Open Scope nat_scope.
Definition indexed_offset_queries bindings :=
 let built:=integer_table_with_work bindings in
 ((fun pc=>let found:=integer_lookup_work(fst built)pc in
 (match fst found with Some value=>value|None=>0%Z end,snd found)),snd built).
Definition indexed_site_queries sites :=
 let mapped:=construction_map(fun pc=>(pc,tt))sites in
 let built:=integer_table_with_work(fst mapped) in
 ((fun pc=>let found:=integer_lookup_work(fst built)pc in
 (match fst found with Some _=>true|None=>false end,snd found)),snd mapped+snd built).
Theorem indexed_offset_queries_reference bindings :
 (fun pc=>fst(fst(indexed_offset_queries bindings)pc))=indexed_offset bindings.
Proof. reflexivity. Qed.
Theorem indexed_site_queries_reference sites :
 (fun pc=>fst(fst(indexed_site_queries sites)pc))=indexed_site sites.
Proof. unfold indexed_site_queries,indexed_site;rewrite construction_map_exact;reflexivity. Qed.
Theorem indexed_offset_queries_preparation bindings :
 snd(indexed_offset_queries bindings)=snd(indexed_offset_work bindings).
Proof. reflexivity. Qed.
Theorem indexed_site_queries_preparation sites :
 snd(indexed_site_queries sites)=snd(indexed_site_work sites).
Proof. reflexivity. Qed.
Theorem indexed_offset_queries_bound bindings pc :
 snd(fst(indexed_offset_queries bindings)pc)<=S(integer_binding_width bindings).
Proof. unfold indexed_offset_queries;cbn [fst snd];apply integer_lookup_table_width;apply integer_binding_width_covers. Qed.
Theorem indexed_site_queries_bound sites pc :
 snd(fst(indexed_site_queries sites)pc)<=S(integer_binding_width(map(fun pc=>(pc,tt))sites)).
Proof.
 unfold indexed_site_queries;rewrite construction_map_exact;cbn [fst snd];apply integer_lookup_table_width;apply integer_binding_width_covers.
Qed.
Fixpoint count_query_list {A} (check:A->(bool*nat)*nat) (rows:list A) : (bool*nat)*nat :=
 match rows with
 |nil=>((true,1),0)
 |row::rest=>let checked:=check row in
 if fst(fst checked) then let tail:=count_query_list check rest in
 ((fst(fst tail),S(snd(fst checked)+snd(fst tail))),snd checked+snd tail)
 else ((false,S(snd(fst checked))),snd checked) end.
Theorem count_query_list_reference A (check:A->(bool*nat)*nat) rows :
 fst(count_query_list check rows)=count_list_check_work(fun row=>fst(check row))rows.
Proof.
 induction rows as [|row rest IH];[reflexivity|].
 cbn [count_query_list count_list_check_work].
 destruct(check row)as[[valid work]queries];cbn [fst snd].
 destruct valid;[|reflexivity].
 destruct(count_query_list check rest)as[[tailvalid tailwork]tailqueries];cbn [fst snd] in IH |- *.
 rewrite <-IH;reflexivity.
Qed.
Lemma count_list_check_ext A (first second:A->bool*nat) rows :
 (forall row,first row=second row)->count_list_check_work first rows=count_list_check_work second rows.
Proof.
 intro H;induction rows as[|row rest IH];[reflexivity|].
 cbn [count_list_check_work];rewrite H,IH;reflexivity.
Qed.
Theorem count_query_list_bound A (check:A->(bool*nat)*nat) budget rows :
 (forall row,List.In row rows->snd(check row)<=budget row)->
 snd(count_query_list check rows)<=fold_right(fun row total=>budget row+total)0 rows.
Proof.
 intro H;induction rows as[|row rest IH];[reflexivity|].
 cbn [count_query_list fold_right].
 assert(Hhead:snd(check row)<=budget row) by (apply H;now left).
 assert(Htail:snd(count_query_list check rest)<=fold_right(fun row total=>budget row+total)0 rest).
 { apply IH;intros x Hin;apply H;now right. }
 destruct(check row)as[[valid work]queries];cbn [fst snd] in *;destruct valid;
 cbn [snd];lia.
Qed.
Theorem count_query_list_uniform A (check:A->(bool*nat)*nat) budget rows :
 (forall row,snd(check row)<=budget)->
 snd(count_query_list check rows)<=budget*List.length rows.
Proof.
 intro H;pose proof(count_query_list_bound A check (fun _=>budget) rows (fun row _=>H row)) as Hb.
 assert(Heq:fold_right(fun (_:A) total=>budget+total)0 rows=budget*List.length rows).
 { clear H Hb;induction rows as[|x xs IH];cbn [fold_right List.length];[nia|rewrite IH;nia]. }
 change (snd(count_query_list check rows)<=fold_right(fun (_:A) total=>budget+total)0 rows) in Hb;rewrite Heq in Hb;exact Hb.
Qed.
Print Assumptions indexed_offset_queries_reference.
Print Assumptions count_query_list_reference.
Print Assumptions count_query_list_bound.
