(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import PotentialLookup AssemblyPotentialBase Invariant
 AssemblyValues AssemblyOrderValues AssemblyMemoryCFG AssemblyMemoryPotential AssemblyMemoryProgress
 AssemblyAffineForm AssemblyAffinePotential.
Local Open Scope Z_scope.
Definition memory_lookup_potential_row p (site:Z->bool) terms (offset:Z->Z) a :=
 (0<=?affine_lower terms(value_registers(order_value_core(fst a)))+offset(value_pc(order_value_core(fst a)))) &&
 match memory_affine_effects p terms a with None=>false
 |Some effects=>forallb(fun e=>fst e+offset(snd e)+indexed_charge site(value_pc(order_value_core(fst a)))
 <=?offset(value_pc(order_value_core(fst a))))effects end.
Lemma memory_lookup_potential_row_reference p sites terms offsets a :
 memory_lookup_potential_row p (indexed_site sites) terms (indexed_offset offsets) a=
 memory_potential_row p sites terms offsets a.
Proof.
 unfold memory_lookup_potential_row,memory_potential_row; rewrite indexed_offset_reference.
 destruct(memory_affine_effects p terms a)as[effects|];[|reflexivity].
 f_equal; apply lookup_forallb_ext; intro e.
 now rewrite !indexed_offset_reference,indexed_charge_reference.
Qed.
Definition memory_lookup_progress_row p (site:Z->bool) (rank:Z->Z) cap a :=
 let pc:=value_pc(order_value_core(fst a)) in
 (0<=?rank pc) && (rank pc<=?cap) &&
 if site pc then true else match memory_cfg_outputs p a with
 |None=>false|Some outputs=>forallb(fun b=>rank(value_pc(order_value_core(fst b)))<?rank pc)outputs end.
Lemma memory_lookup_progress_row_reference p sites ranks cap a :
 memory_lookup_progress_row p (indexed_site sites) (indexed_offset ranks) cap a=
 memory_progress_row p sites ranks cap a.
Proof.
 unfold memory_lookup_progress_row,memory_progress_row.
 rewrite !indexed_offset_reference,indexed_site_reference.
 destruct(existsb _ sites);[reflexivity|].
 destruct(memory_cfg_outputs p a)as[outputs|];[|reflexivity].
 f_equal; apply lookup_forallb_ext; intro b; now rewrite indexed_offset_reference.
Qed.
Definition memory_lookup_progress p evidence site rank cap :=
 (0<=?cap) && (match memory_cfg_image p (memory_cfg_exit p) with None=>true|Some _=>false end) &&
 forallb(fun i=>match bounded_annotation evidence i with None=>false
 |Some a=>memory_cfg_admitted p a && memory_lookup_progress_row p site rank cap a end)
 (seq 0(annotation_count evidence)).
Lemma memory_lookup_progress_reference p evidence sites ranks cap :
 memory_lookup_progress p evidence (indexed_site sites) (indexed_offset ranks) cap=
 memory_progress_check p evidence sites ranks cap.
Proof.
 unfold memory_lookup_progress,memory_progress_check; f_equal.
 apply lookup_forallb_ext; intro i; destruct(bounded_annotation evidence i);[|reflexivity].
 now rewrite memory_lookup_progress_row_reference.
Qed.
Definition memory_lookup_potential p evidence site terms offset upper :=
 affine_valid terms &&
 (affine_upper terms(value_registers(order_value_core(fst(memory_cfg_entry p))))+
 offset(value_pc(order_value_core(fst(memory_cfg_entry p))))<=?upper) &&
 forallb(fun i=>match bounded_annotation evidence i with None=>false
 |Some a=>memory_cfg_admitted p a && memory_lookup_potential_row p site terms offset a end)
 (seq 0(annotation_count evidence)).
Lemma memory_lookup_potential_reference p evidence sites terms offsets upper :
 memory_lookup_potential p evidence (indexed_site sites) terms (indexed_offset offsets) upper=
 affine_valid terms &&
 (affine_upper terms(value_registers(order_value_core(fst(memory_cfg_entry p))))+
 potential_offset offsets(value_pc(order_value_core(fst(memory_cfg_entry p))))<=?upper) &&
 forallb(fun i=>match bounded_annotation evidence i with None=>false
 |Some a=>memory_cfg_admitted p a && memory_potential_row p sites terms offsets a end)
 (seq 0(annotation_count evidence)).
Proof.
 unfold memory_lookup_potential; rewrite indexed_offset_reference; f_equal.
 apply lookup_forallb_ext; intro i; destruct(bounded_annotation evidence i);[|reflexivity].
 now rewrite memory_lookup_potential_row_reference.
Qed.
Definition memory_lookup_total_check p evidence sites terms offsets upper ranks cap :=
 let site:=indexed_site sites in let offset:=indexed_offset offsets in let rank:=indexed_offset ranks in
 check_invariant(memory_cfg_ops p) tt evidence &&
 memory_lookup_potential p evidence site terms offset upper && memory_lookup_progress p evidence site rank cap.
Theorem memory_lookup_total_reference p evidence sites terms offsets upper ranks cap :
 memory_lookup_total_check p evidence sites terms offsets upper ranks cap=
 memory_total_check p evidence sites terms offsets upper ranks cap.
Proof.
 unfold memory_lookup_total_check,memory_total_check,memory_potential_check.
 rewrite memory_lookup_potential_reference,memory_lookup_progress_reference.
 now rewrite !andb_assoc.
Qed.
