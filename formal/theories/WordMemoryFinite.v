(* SPDX-License-Identifier: BSD-3-Clause
   Finite architectural memory annotations. Word indices outside the supplied
   region are not silently admitted as accesses. The denotation remains total. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import Word32 WordMemory WordMemoryValues.
Import ListNotations.
Definition finite_word_memory := list word_cell.
Definition finite_memory_meaning (cells:finite_word_memory) : abstract_word_memory :=
 fun address=>nth address cells UninitializedWord.
Definition finite_memory_gamma cells := word_memory_gamma (finite_memory_meaning cells).
Fixpoint finite_memory_includedb (left right:finite_word_memory) := match left,right with
 | [],[]=>true | a::xs,b::ys=>cell_numeric_includedb a b && finite_memory_includedb xs ys
 | _,_=>false end.
Theorem finite_memory_includedb_sound left right : finite_memory_includedb left right=true ->
 forall concrete,finite_memory_gamma left concrete -> finite_memory_gamma right concrete.
Proof.
 assert (Hpoint:forall left right,finite_memory_includedb left right=true -> forall address,
 cell_numeric_includedb (finite_memory_meaning left address) (finite_memory_meaning right address)=true).
 { intros cells0; induction cells0 as [|a xs IH]; intros [|b ys] H query; simpl in H; try discriminate.
   - unfold finite_memory_meaning; destruct query; apply cell_numeric_includedb_refl.
   - apply andb_true_iff in H as [Hab Hrest]. destruct query; unfold finite_memory_meaning; simpl; [exact Hab|apply IH; exact Hrest]. }
 intros H concrete Hg; apply (word_memory_numeric_inclusion _ _ (Hpoint left right H) concrete Hg).
Qed.
Theorem finite_memory_includedb_refl cells : finite_memory_includedb cells cells=true.
Proof. induction cells; simpl; auto; rewrite cell_numeric_includedb_refl,IHcells; reflexivity. Qed.
Fixpoint finite_memory_write (cells:finite_word_memory) (index:nat) cell : option finite_word_memory :=
 match cells,index with
 | [],_=>None | _::rest,O=>Some(cell::rest)
 | old::rest,S n=>option_map (cons old) (finite_memory_write rest n cell) end.
Lemma finite_memory_write_lookup cells index cell result :
 finite_memory_write cells index cell=Some result -> forall query,
 finite_memory_meaning result query=
 if Nat.eqb query index then cell else finite_memory_meaning cells query.
Proof.
 revert index result; induction cells as [|old rest IH]; intros [|index] result H query;
 simpl in H; try discriminate.
 - inversion H; subst; destruct query; reflexivity.
 - destruct (finite_memory_write rest index cell) as [tail|] eqn:Ht; simpl in H; try discriminate.
   inversion H; subst; destruct query; unfold finite_memory_meaning; simpl; [reflexivity|]. apply IH; exact Ht.
Qed.
Lemma finite_memory_write_length cells index cell result :
 finite_memory_write cells index cell=Some result -> length result=length cells.
Proof.
 revert index result; induction cells as [|old rest IH]; intros [|index] result H;
 simpl in H; try discriminate.
 - inversion H; reflexivity.
 - destruct (finite_memory_write rest index cell) eqn:Ht; simpl in H; try discriminate.
   inversion H; subst; simpl; f_equal; eapply IH; eauto.
Qed.
Theorem finite_memory_write_contains cells concrete index cell word result :
 finite_memory_write cells index cell=Some result -> finite_memory_gamma cells concrete ->
 cell_gamma cell word -> finite_memory_gamma result (concrete_word_store concrete index word).
Proof.
 intros Hwrite Hmemory Hword query. unfold concrete_word_store.
 rewrite (finite_memory_write_lookup _ _ _ _ Hwrite query).
 destruct (Nat.eqb query index); auto.
Qed.
Definition finite_memory_weak_write cells index cell :=
 finite_memory_write cells index (cell_join (finite_memory_meaning cells index) cell).
Lemma finite_memory_weak_write_preserves cells index cell result :
 finite_memory_weak_write cells index cell=Some result -> forall query word,
 cell_gamma (finite_memory_meaning cells query) word -> cell_gamma (finite_memory_meaning result query) word.
Proof.
 unfold finite_memory_weak_write; intros H query word Hw.
 rewrite (finite_memory_write_lookup _ _ _ _ H query).
 destruct (Nat.eqb query index) eqn:He; [apply Nat.eqb_eq in He; subst; apply cell_join_left|]; assumption.
Qed.
Lemma finite_memory_weak_write_new cells index cell result word :
 finite_memory_weak_write cells index cell=Some result -> cell_gamma cell word ->
 cell_gamma (finite_memory_meaning result index) word.
Proof.
 unfold finite_memory_weak_write; intros H Hw.
 rewrite (finite_memory_write_lookup _ _ _ _ H index),Nat.eqb_refl.
 apply cell_join_right; exact Hw.
Qed.
Fixpoint finite_memory_weak_writes cells addresses cell : option finite_word_memory :=
 match addresses with []=>Some cells | address::rest=>
 match finite_memory_weak_write cells address cell with
 | None=>None | Some next=>finite_memory_weak_writes next rest cell end end.
Lemma finite_memory_weak_writes_preserve addresses cells cell result :
 finite_memory_weak_writes cells addresses cell=Some result -> forall query word,
 cell_gamma (finite_memory_meaning cells query) word -> cell_gamma (finite_memory_meaning result query) word.
Proof.
 revert cells result; induction addresses; intros cells result H query word Hw; simpl in H.
 - inversion H; subst; exact Hw.
 - destruct (finite_memory_weak_write cells a cell) eqn:Hs; try discriminate.
   eapply IHaddresses; [exact H|]. eapply finite_memory_weak_write_preserves; eauto.
Qed.
Lemma finite_memory_weak_writes_new addresses cells cell result address word :
 finite_memory_weak_writes cells addresses cell=Some result -> In address addresses -> cell_gamma cell word ->
 cell_gamma (finite_memory_meaning result address) word.
Proof.
 revert cells result; induction addresses as [|head rest IH]; intros cells result H Hin Hw; [contradiction|].
 simpl in H. destruct (finite_memory_weak_write cells head cell) as [next|] eqn:Hs; try discriminate.
 destruct Hin as [Heq|Hin].
 - subst head. eapply finite_memory_weak_writes_preserve; [exact H|].
   eapply finite_memory_weak_write_new; eauto.
 - eapply IH; eauto.
Qed.
Definition finite_memory_store cells addresses cell := match addresses with
 | []=>None | [address]=>finite_memory_write cells address cell
 | _=>finite_memory_weak_writes cells addresses cell end.
Theorem finite_memory_store_contains cells concrete addresses cell address word result :
 finite_memory_store cells addresses cell=Some result -> finite_memory_gamma cells concrete ->
 In address addresses -> cell_gamma cell word ->
 finite_memory_gamma result (concrete_word_store concrete address word).
Proof.
 destruct addresses as [|head [|next rest]]; simpl; try discriminate.
 - intros H Hm [Heq|Hfalse] Hw; [subst head|contradiction]. eapply finite_memory_write_contains; eauto.
 - intros H Hm Hin Hw query.
   change (finite_memory_weak_writes cells (head::next::rest) cell=Some result) in H. unfold concrete_word_store.
   destruct (Nat.eqb query address) eqn:Heq.
   + apply Nat.eqb_eq in Heq; subst query. eapply finite_memory_weak_writes_new; eauto.
   + eapply finite_memory_weak_writes_preserve; eauto.
Qed.
Definition finite_memory_load cells addresses :=
 if forallb (fun address=>Nat.ltb address (length cells)) addresses
 then load_word_candidates (finite_memory_meaning cells) addresses else None.
Theorem finite_memory_load_contains cells concrete addresses result address :
 finite_memory_load cells addresses=Some result -> finite_memory_gamma cells concrete ->
 In address addresses -> cell_gamma result (concrete address).
Proof.
 unfold finite_memory_load; destruct (forallb _ addresses); try discriminate.
 apply load_word_candidates_contains.
Qed.
Theorem finite_memory_load_in_range cells addresses result :
 finite_memory_load cells addresses=Some result -> forall address,In address addresses -> (address<length cells)%nat.
Proof.
 unfold finite_memory_load; destruct (forallb _ addresses) eqn:Hrange; try discriminate.
 intros _ address Hin; apply Nat.ltb_lt; apply forallb_forall with (x:=address) in Hrange; assumption.
Qed.
Lemma finite_memory_weak_writes_length addresses cells cell result :
 finite_memory_weak_writes cells addresses cell=Some result -> length result=length cells.
Proof.
 revert cells result; induction addresses; intros cells result H; simpl in H.
 - inversion H; reflexivity.
 - destruct (finite_memory_weak_write cells a cell) as [next|] eqn:Hs; try discriminate.
   rewrite (IHaddresses _ _ H). unfold finite_memory_weak_write in Hs.
   eapply finite_memory_write_length; eauto.
Qed.
Theorem finite_memory_store_length cells addresses cell result :
 finite_memory_store cells addresses cell=Some result -> length result=length cells.
Proof.
 destruct addresses as [|head [|next rest]]; [discriminate|apply finite_memory_write_length|].
 apply finite_memory_weak_writes_length.
Qed.
