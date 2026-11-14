(* SPDX-License-Identifier: BSD-3-Clause
   Indexed value closure followed by independent potential and progress checks.
   Refinement proofs do not execute the reference coverage search. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import AssemblyValues AssemblyOrderValues AssemblyOrderIndexed
 AssemblyOrderPotential AssemblyOrderProgress AssemblyOrderTermination
 AssemblyAffineForm AssemblyAffinePotential AssemblyPotentialBase.
Definition order_indexed_total_check program exit initial rows entry refs
 sites terms offsets upper ranks cap :=
 order_indexed_check program exit initial rows entry refs && affine_valid terms &&
 (affine_upper terms (value_registers (order_value_core initial))+
 potential_offset offsets (value_pc (order_value_core initial)) <=? upper)%Z &&
 forallb (order_potential_row program sites terms offsets) rows &&
 order_progress_check program exit rows sites ranks cap.
Theorem order_indexed_total_refines program exit initial rows entry refs
 sites terms offsets upper ranks cap :
 order_indexed_total_check program exit initial rows entry refs sites terms offsets upper ranks cap=true ->
 order_total_check program exit initial rows sites terms offsets upper ranks cap=true.
Proof.
 unfold order_indexed_total_check,order_total_check,order_potential_check.
 rewrite !andb_true_iff. intros [[[[Hv Ht] Hu] Hr] Hp].
 repeat split; try assumption. eapply order_indexed_refines; exact Hv.
Qed.
