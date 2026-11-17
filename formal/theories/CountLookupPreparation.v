(* SPDX-License-Identifier: BSD-3-Clause
   Retain construction costs of immutable count lookup closures. Sparse integer
   keys retain their explicit bit-path cost; no fixed-width premise is assumed. *)
From Stdlib Require Import List ZArith Arith Lia.
From WcetProof Require Import IntegerLookup PotentialLookup ArrayConstructionWork.
Local Open Scope nat_scope.
Definition indexed_offset_work (bindings:list(Z*Z)) :=
 let built:=integer_table_with_work bindings in
 ((fun pc=>match integer_lookup(fst built)pc with Some value=>value|None=>0%Z end),snd built).
Definition indexed_site_work (sites:list Z) :=
 let mapped:=construction_map(fun pc=>(pc,tt)) sites in
 let built:=integer_table_with_work(fst mapped) in
 ((fun pc=>match integer_lookup(fst built)pc with Some _=>true|None=>false end),snd mapped+snd built).
Theorem indexed_offset_work_reference bindings :
 fst(indexed_offset_work bindings)=indexed_offset bindings.
Proof. reflexivity. Qed.
Theorem indexed_site_work_reference sites :
 fst(indexed_site_work sites)=indexed_site sites.
Proof. unfold indexed_site_work,indexed_site;rewrite construction_map_exact;reflexivity. Qed.
Theorem indexed_offset_work_exact bindings :
 snd(indexed_offset_work bindings)=1+List.length bindings+integer_binding_bits bindings.
Proof. unfold indexed_offset_work;cbn [snd];rewrite integer_table_work_exact;lia. Qed.
Theorem indexed_site_work_exact sites :
 snd(indexed_site_work sites)=2+2*List.length sites+integer_binding_bits(map(fun pc=>(pc,tt))sites).
Proof.
 unfold indexed_site_work;rewrite construction_map_exact;cbn [fst snd].
 rewrite integer_table_work_exact,length_map;lia.
Qed.
Print Assumptions indexed_offset_work_reference.
Print Assumptions indexed_site_work_reference.
Print Assumptions indexed_offset_work_exact.
Print Assumptions indexed_site_work_exact.
