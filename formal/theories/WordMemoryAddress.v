(* SPDX-License-Identifier: BSD-3-Clause
   Exhaustive effective-address coverage for word accesses. Enumeration budgets
   may yield Unknown; they never remove an address from an accepted transfer. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import Word32 WordMemory WordMemoryFinite.
Import ListNotations.
Open Scope Z_scope.
Definition word_effective_address base offset := word_unsigned (word_wrap (base+offset)).
Definition memory_interval_values bounds :=
 map (fun n=>interval_lower bounds+Z.of_nat n)
 (seq 0 (Z.to_nat (interval_upper bounds-interval_lower bounds+1))).
Lemma memory_interval_values_cover bounds value : interval_gamma bounds value ->
 In value (memory_interval_values bounds).
Proof.
 intros [_ Hbounds]; unfold memory_interval_values; apply in_map_iff.
 exists (Z.to_nat (value-interval_lower bounds)); split.
 - rewrite Z2Nat.id by lia; lia.
 - apply in_seq; split; [lia|]. apply Nat2Z.inj_lt.
   rewrite !Z2Nat.id by lia; lia.
Qed.
Fixpoint memory_check_indices lower upper offset bases : option (list nat) :=
 match bases with []=>Some [] | base::rest=>
 match checked_word_index lower upper (word_effective_address base offset),
 memory_check_indices lower upper offset rest with
 | Some index,Some indices=>Some(index::indices) | _,_=>None end end.
Lemma memory_check_indices_cover lower upper offset bases indices :
 memory_check_indices lower upper offset bases=Some indices -> forall base,In base bases ->
 exists index,In index indices /\ checked_word_index lower upper (word_effective_address base offset)=Some index.
Proof.
 revert indices; induction bases as [|head rest IH]; intros indices H base Hin; [contradiction|].
 simpl in H. destruct (checked_word_index lower upper (word_effective_address head offset)) as [index|] eqn:Ha;
 destruct (memory_check_indices lower upper offset rest) as [tail|] eqn:Ht; try discriminate.
 inversion H; subst indices. destruct Hin as [Heq|Hin].
 - subst head; exists index; split; [left;reflexivity|exact Ha].
 - destruct (IH tail eq_refl base Hin) as [i [Hi He]]. exists i; split; [right;exact Hi|exact He].
Qed.
Definition word_memory_addresses (cells:finite_word_memory) (budget:nat) bounds offset :=
 if (interval_lower bounds <=? interval_upper bounds) &&
    (interval_upper bounds-interval_lower bounds+1 <=? Z.of_nat budget)
 then memory_check_indices 0 (Z.of_nat (length cells)-1) offset (memory_interval_values bounds)
 else None.
Theorem word_memory_addresses_cover cells budget bounds offset indices base :
 word_memory_addresses cells budget bounds offset=Some indices -> interval_gamma bounds base ->
 exists index,In index indices /\
 checked_word_index 0 (Z.of_nat (length cells)-1) (word_effective_address base offset)=Some index /\
 (index<length cells)%nat.
Proof.
 unfold word_memory_addresses; destruct (_ && _) eqn:Hguard; [|discriminate].
 intros H Hg. destruct (memory_check_indices_cover _ _ _ _ _ H base (memory_interval_values_cover _ _ Hg))
 as [index [Hin Hindex]]. exists index; split; [exact Hin|]. split; [exact Hindex|].
 apply checked_word_index_sound in Hindex as [_ [_ [Hr _]]].
 apply Nat2Z.inj_lt; lia.
Qed.
Theorem word_memory_addresses_nonempty cells budget bounds offset indices base :
 word_memory_addresses cells budget bounds offset=Some indices -> interval_gamma bounds base -> indices<>[].
Proof.
 intros H Hg He. destruct (word_memory_addresses_cover _ _ _ _ _ _ H Hg) as [index [Hin _]].
 rewrite He in Hin; contradiction.
Qed.
Theorem word_memory_address_work_budget cells budget bounds offset indices :
 word_memory_addresses cells budget bounds offset=Some indices ->
 (length (memory_interval_values bounds)<=budget)%nat.
Proof.
 unfold word_memory_addresses; destruct (_ && _) eqn:Hguard; [|discriminate].
 intros _. apply andb_true_iff in Hguard as [Hlo Hsize]. apply Z.leb_le in Hlo,Hsize.
 unfold memory_interval_values; rewrite length_map,length_seq. apply Nat2Z.inj_le.
 rewrite Z2Nat.id by lia; exact Hsize.
Qed.
