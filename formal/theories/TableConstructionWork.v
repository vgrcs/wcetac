(* SPDX-License-Identifier: BSD-3-Clause
   Preparation of immutable checker tables. Count mapping, list scans, writes
   and requested initialization slots; scalar arithmetic/runtime costs remain separate. *)
From Stdlib Require Import List Arith Lia Bool.
From WcetProof Require Import CountArray InvariantArray FiniteTable ArrayConstructionWork.
Definition table_construction_units work :=
 construction_list_nodes work + construction_writes work + construction_requested_slots work.
Definition finite_table_build_work {A} (xs:list A) :=
 let mapped:=construction_map (@Some A) xs in
 let built:=count_array_of_list_work None (fst mapped) in
 (fst built,snd mapped+table_construction_units(snd built)).
Theorem finite_table_build_work_reference A (xs:list A) :
 fst(finite_table_build_work xs)=finite_table_build xs.
Proof.
 unfold finite_table_build_work,finite_table_build; rewrite construction_map_exact; cbn [fst snd].
 apply count_array_of_list_work_refines.
Qed.
Theorem finite_table_build_work_bound A (xs:list A) :
 snd(finite_table_build_work xs)<=5*List.length xs+3.
Proof.
 unfold finite_table_build_work; rewrite construction_map_exact; cbn [fst snd].
 pose proof(count_array_of_list_work_bounds (option A) None (map (@Some A) xs)) as H.
 cbn zeta in H; rewrite length_map in H; unfold table_construction_units; lia.
Qed.
Definition invariant_array_of_lists_work {A} entry (annotations:list A) (references:list(list(option nat))) :=
 let na:=construction_length annotations in
 let nr:=construction_length references in
 if Nat.eqb (fst na) (fst nr) then
 let aa:=finite_table_build_work annotations in
 let rr:=finite_table_build_work references in
 (match fst aa,fst rr with Some a,Some r=>Some(InvariantArrays entry a r) |_,_=>None end,
 S(snd na+snd nr+snd aa+snd rr))
 else (None,S(snd na+snd nr)).
Theorem invariant_array_of_lists_work_reference A entry (annotations:list A) references :
 fst(invariant_array_of_lists_work entry annotations references)=invariant_array_of_lists entry annotations references.
Proof.
 unfold invariant_array_of_lists_work,invariant_array_of_lists.
 rewrite !construction_length_exact; cbn [fst snd].
 destruct (Nat.eqb (List.length annotations) (List.length references)); [|reflexivity].
 rewrite !finite_table_build_work_reference; reflexivity.
Qed.
Theorem invariant_array_of_lists_work_bound A entry (annotations:list A) references :
 snd(invariant_array_of_lists_work entry annotations references)<=
 6*(List.length annotations+List.length references)+9.
Proof.
 unfold invariant_array_of_lists_work; rewrite !construction_length_exact; cbn [fst snd].
 pose proof(finite_table_build_work_bound A annotations).
 pose proof(finite_table_build_work_bound _ references).
 destruct (Nat.eqb (List.length annotations) (List.length references)); cbn [snd]; lia.
Qed.
Definition finite_table_build_measured {A} (xs:list A) := fst(finite_table_build_work xs).
Definition invariant_array_of_lists_measured {A} entry (annotations:list A) references :=
 fst(invariant_array_of_lists_work entry annotations references).
Print Assumptions finite_table_build_work_reference.
Print Assumptions finite_table_build_work_bound.
Print Assumptions invariant_array_of_lists_work_reference.
Print Assumptions invariant_array_of_lists_work_bound.

Definition translated_invariant_array_work {A B} (translate:A->B) entry annotations references :=
 let mapped:=construction_map translate annotations in
 let arrays:=invariant_array_of_lists_work entry (fst mapped) references in
 (fst arrays,snd mapped+snd arrays).
Theorem translated_invariant_array_work_reference A B (translate:A->B) entry annotations references :
 fst(translated_invariant_array_work translate entry annotations references)=
 invariant_array_of_lists entry (map translate annotations) references.
Proof.
 unfold translated_invariant_array_work; rewrite construction_map_exact; cbn [fst snd].
 apply invariant_array_of_lists_work_reference.
Qed.
Theorem translated_invariant_array_work_bound A B (translate:A->B) entry annotations references :
 snd(translated_invariant_array_work translate entry annotations references)<=
 7*List.length annotations+6*List.length references+10.
Proof.
 unfold translated_invariant_array_work; rewrite construction_map_exact; cbn [fst snd].
 pose proof(invariant_array_of_lists_work_bound B entry (map translate annotations) references) as H.
 rewrite length_map in H; lia.
Qed.
