(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import PotentialLookup AssemblyPotentialBase
 AssemblyValues AssemblyOrderValues AssemblyOrderPotential AssemblyOrderProgress
 AssemblyAffineForm AssemblyAffinePotential.
Local Open Scope Z_scope.
Definition order_lookup_potential_row program (site:Z->bool) terms (offset:Z->Z) a :=
 (0<=?affine_lower terms(value_registers(order_value_core a))+offset(value_pc(order_value_core a))) &&
 match program(value_pc(order_value_core a)) with
 |None=>true
 |Some ins=>match order_effects terms a ins with
 |None=>false
 |Some effects=>forallb(fun e=>fst e+offset(snd e)+indexed_charge site(value_pc(order_value_core a))
 <=?offset(value_pc(order_value_core a)))effects end end.
Lemma order_lookup_potential_row_reference program sites terms offsets a :
 order_lookup_potential_row program (indexed_site sites) terms (indexed_offset offsets) a=
 order_potential_row program sites terms offsets a.
Proof.
 unfold order_lookup_potential_row,order_potential_row.
 rewrite indexed_offset_reference.
 destruct(program(value_pc(order_value_core a)))as[ins|];[|reflexivity].
 destruct(order_effects terms a ins)as[effects|];[|reflexivity].
 f_equal; apply lookup_forallb_ext; intro e.
 now rewrite !indexed_offset_reference,indexed_charge_reference.
Qed.
Definition order_lookup_progress_row program (site:Z->bool) (rank:Z->Z) cap a :=
 let pc:=value_pc(order_value_core a) in
 (0<=?rank pc) && (rank pc<=?cap) &&
 if site pc then true else
 match program pc with None=>true|Some _=>match order_successors program a with
 |None=>false|Some outputs=>forallb(fun b=>rank(value_pc(order_value_core b))<?rank pc)outputs end end.
Lemma order_lookup_progress_row_reference program sites ranks cap a :
 order_lookup_progress_row program (indexed_site sites) (indexed_offset ranks) cap a=
 order_progress_row program sites ranks cap a.
Proof.
 unfold order_lookup_progress_row,order_progress_row.
 rewrite !indexed_offset_reference,indexed_site_reference.
 destruct(existsb _ sites);[reflexivity|].
 destruct(program(value_pc(order_value_core a)));[|reflexivity].
 destruct(order_successors program a)as[outputs|];[|reflexivity].
 f_equal; apply lookup_forallb_ext; intro b; now rewrite indexed_offset_reference.
Qed.
Definition order_lookup_progress program exit rows site rank cap :=
 (0<=?cap) && (match program exit with None=>true|Some _=>false end) &&
 forallb(order_lookup_progress_row program site rank cap)rows.
Lemma order_lookup_progress_reference program exit rows sites ranks cap :
 order_lookup_progress program exit rows (indexed_site sites) (indexed_offset ranks) cap=
 order_progress_check program exit rows sites ranks cap.
Proof.
 unfold order_lookup_progress,order_progress_check; f_equal.
 apply lookup_forallb_ext; intro a; apply order_lookup_progress_row_reference.
Qed.
Definition order_lookup_potential program initial rows site terms offset upper :=
 affine_valid terms &&
 (affine_upper terms(value_registers(order_value_core initial))+offset(value_pc(order_value_core initial))<=?upper) &&
 forallb(order_lookup_potential_row program site terms offset)rows.
Lemma order_lookup_potential_reference program initial rows sites terms offsets upper :
 order_lookup_potential program initial rows (indexed_site sites) terms (indexed_offset offsets) upper=
 affine_valid terms &&
 (affine_upper terms(value_registers(order_value_core initial))+potential_offset offsets(value_pc(order_value_core initial))<=?upper) &&
 forallb(order_potential_row program sites terms offsets)rows.
Proof.
 unfold order_lookup_potential; rewrite indexed_offset_reference; f_equal.
 apply lookup_forallb_ext; intro a; apply order_lookup_potential_row_reference.
Qed.
