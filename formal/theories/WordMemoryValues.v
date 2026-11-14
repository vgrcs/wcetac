(* SPDX-License-Identifier: BSD-3-Clause
   Numeric memory-value operations. Addresses must be independently covered;
   tags, effective-address generation and pipeline integration are separate. *)
From Stdlib Require Import List Bool ZArith Lia.
From WcetProof Require Import Word32 WordMemory.
Import ListNotations.
Open Scope Z_scope.
Definition cell_interval cell := match cell with
 | UninitializedWord => SignedInterval word_minimum word_maximum
 | InitializedWord bounds => bounds end.
Theorem cell_interval_gamma cell word :
 interval_gamma (cell_interval cell) word <-> cell_gamma cell word.
Proof. destruct cell; unfold cell_interval,cell_gamma; simpl; unfold interval_gamma; simpl; tauto. Qed.
Definition cell_numeric_includedb a b :=
 (interval_lower (cell_interval b) <=? interval_lower (cell_interval a)) &&
 (interval_upper (cell_interval a) <=? interval_upper (cell_interval b)).
Theorem cell_numeric_includedb_sound a b : cell_numeric_includedb a b=true ->
 forall word,cell_gamma a word -> cell_gamma b word.
Proof.
 unfold cell_numeric_includedb; rewrite andb_true_iff, !Z.leb_le.
 intros H word Hw. apply (proj1 (cell_interval_gamma b word)).
 apply (proj2 (cell_interval_gamma a word)) in Hw.
 eapply interval_inclusion_sound; [unfold interval_included; exact H|exact Hw].
Qed.
Theorem cell_numeric_includedb_refl a : cell_numeric_includedb a a=true.
Proof. unfold cell_numeric_includedb; rewrite !Z.leb_refl; reflexivity. Qed.
Fixpoint load_word_candidates (memory:abstract_word_memory) (addresses:list nat) : option word_cell :=
 match addresses with
 | []=>None
 | address::rest=>match load_word_candidates memory rest with
   | None=>Some (memory address)
   | Some cell=>Some (cell_join (memory address) cell) end end.
Theorem load_word_candidates_contains abstract concrete addresses result address :
 load_word_candidates abstract addresses=Some result ->
 word_memory_gamma abstract concrete -> In address addresses ->
 cell_gamma result (concrete address).
Proof.
 revert result; induction addresses as [|head rest IH]; intros result Hload Hmemory Hin;
 simpl in Hload; [discriminate|].
 destruct (load_word_candidates abstract rest) as [cell|] eqn:Hr.
 - inversion Hload; subst result. destruct Hin as [Heq|Hin].
   + subst head; apply cell_join_left,Hmemory.
   + apply cell_join_right; eapply IH; eauto.
 - inversion Hload; subst result. destruct Hin as [Heq|Hin].
   + subst head; apply Hmemory.
   + destruct rest; [contradiction|]. simpl in Hr.
     destruct (load_word_candidates abstract rest); discriminate.
Qed.
Theorem load_word_candidates_nonempty memory addresses :
 addresses<>[] -> exists result,load_word_candidates memory addresses=Some result.
Proof.
 destruct addresses; [contradiction|]. simpl.
 destruct (load_word_candidates memory addresses); eauto.
Qed.
Definition word_memory_join left right : abstract_word_memory :=
 fun address=>cell_join (left address) (right address).
Theorem word_memory_join_left a b concrete : word_memory_gamma a concrete ->
 word_memory_gamma (word_memory_join a b) concrete.
Proof. intros H address; apply cell_join_left,H. Qed.
Theorem word_memory_join_right a b concrete : word_memory_gamma b concrete ->
 word_memory_gamma (word_memory_join a b) concrete.
Proof. intros H address; apply cell_join_right,H. Qed.
(* This is a sufficient pointwise order on numeric concretizations. It makes
   no assertion about equality of initialization tags or load provenance. *)
Theorem word_memory_numeric_inclusion a b :
 (forall address,cell_numeric_includedb (a address) (b address)=true) ->
 forall concrete,word_memory_gamma a concrete -> word_memory_gamma b concrete.
Proof. intros H concrete Hmemory address; eapply cell_numeric_includedb_sound; eauto. Qed.
