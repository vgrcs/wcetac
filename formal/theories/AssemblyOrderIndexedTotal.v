(* SPDX-License-Identifier: BSD-3-Clause
   Indexed value closure followed by independent potential and progress checks.
   Refinement proofs do not execute the reference coverage search. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import AssemblyValues AssemblyOrderValues AssemblyOrderIndexed
 AssemblyOrderPotential AssemblyOrderProgress AssemblyOrderTermination
 AssemblyAffineForm AssemblyAffinePotential AssemblyPotentialBase PotentialLookup OrderCountLookup.
Definition order_indexed_total_check program exit initial rows entry refs
 sites terms offsets upper ranks cap :=
 let site:=indexed_site sites in let offset:=indexed_offset offsets in let rank:=indexed_offset ranks in
 order_indexed_check program exit initial rows entry refs &&
 order_lookup_potential program initial rows site terms offset upper &&
 order_lookup_progress program exit rows site rank cap.
Lemma order_indexed_total_reference program exit initial rows entry refs
 sites terms offsets upper ranks cap :
 order_indexed_total_check program exit initial rows entry refs sites terms offsets upper ranks cap=
 order_indexed_check program exit initial rows entry refs && affine_valid terms &&
 (affine_upper terms (value_registers (order_value_core initial))+
 potential_offset offsets (value_pc (order_value_core initial)) <=? upper)%Z &&
 forallb (order_potential_row program sites terms offsets) rows &&
 order_progress_check program exit rows sites ranks cap.
Proof.
 unfold order_indexed_total_check.
 rewrite order_lookup_potential_reference,order_lookup_progress_reference.
 now rewrite !Bool.andb_assoc.
Qed.
Theorem order_indexed_total_refines program exit initial rows entry refs
 sites terms offsets upper ranks cap :
 order_indexed_total_check program exit initial rows entry refs sites terms offsets upper ranks cap=true ->
 order_total_check program exit initial rows sites terms offsets upper ranks cap=true.
Proof.
 rewrite order_indexed_total_reference.
 unfold order_total_check,order_potential_check.
 rewrite !andb_true_iff. intros [[[[Hv Ht] Hu] Hr] Hp].
 repeat split; try assumption. eapply order_indexed_refines; exact Hv.
Qed.
