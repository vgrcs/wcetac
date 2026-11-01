(* SPDX-License-Identifier: BSD-3-Clause *)
(* Numeric word projection of Arm.Memory's storage operations.  An
   uninitialized slot is reachable and denotes an arbitrary machine word;
   it is not the empty collecting state.  Tags, provenance, stack layout and
   source loading require their separate full-state representation adapters. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import Word32.
Import ListNotations.
Open Scope Z_scope.

Inductive word_cell := UninitializedWord | InitializedWord (bounds : signed_interval).
Definition cell_gamma (cell : word_cell) (word : Z) : Prop :=
  match cell with
  | UninitializedWord => word_minimum <= word <= word_maximum
  | InitializedWord bounds => interval_gamma bounds word
  end.
Definition full_word_cell := InitializedWord (SignedInterval word_minimum word_maximum).
Definition cell_join (left right : word_cell) : word_cell :=
  match left, right with
  | UninitializedWord, UninitializedWord => UninitializedWord
  | InitializedWord a, InitializedWord b => InitializedWord (interval_join a b)
  | _, _ => full_word_cell
  end.
Definition cell_included (left right : word_cell) : Prop :=
  match left, right with
  | UninitializedWord, UninitializedWord => True
  | InitializedWord a, InitializedWord b => interval_included a b
  | _, _ => False
  end.

Lemma cell_gamma_word cell word : cell_gamma cell word ->
  word_minimum <= word <= word_maximum.
Proof. destruct cell; unfold cell_gamma, interval_gamma; tauto. Qed.
Theorem cell_join_left a b x : cell_gamma a x -> cell_gamma (cell_join a b) x.
Proof.
  destruct a,b; simpl; auto using interval_join_left.
  all: unfold full_word_cell, cell_gamma, interval_gamma; simpl; intuition.
Qed.
Theorem cell_join_right a b x : cell_gamma b x -> cell_gamma (cell_join a b) x.
Proof.
  destruct a,b; simpl; auto using interval_join_right.
  all: unfold full_word_cell, cell_gamma, interval_gamma; simpl; intuition.
Qed.
Theorem cell_inclusion_sound a b : cell_included a b ->
  forall x, cell_gamma a x -> cell_gamma b x.
Proof. destruct a,b; simpl; try tauto; apply interval_inclusion_sound. Qed.

Definition concrete_word_memory := nat -> Z.
Definition abstract_word_memory := nat -> word_cell.
Definition word_memory_gamma (abstract : abstract_word_memory) (concrete : concrete_word_memory) :=
  forall address, cell_gamma (abstract address) (concrete address).
Definition concrete_word_store (memory : concrete_word_memory) (address : nat) (word : Z) :=
  fun query => if Nat.eqb query address then word else memory query.
Definition strong_word_store (memory : abstract_word_memory) (address : nat) (word : word_cell) :=
  fun query => if Nat.eqb query address then word else memory query.
Definition weak_word_store (memory : abstract_word_memory) (address : nat) (word : word_cell) :=
  strong_word_store memory address (cell_join (memory address) word).

Theorem strong_word_store_contains abstract concrete address cell word :
  word_memory_gamma abstract concrete -> cell_gamma cell word ->
  word_memory_gamma (strong_word_store abstract address cell)
    (concrete_word_store concrete address word).
Proof.
  intros Hmemory Hword query; unfold strong_word_store, concrete_word_store.
  destruct (Nat.eqb query address); auto.
Qed.
Theorem weak_word_store_preserves abstract address cell query word :
  cell_gamma (abstract query) word ->
  cell_gamma (weak_word_store abstract address cell query) word.
Proof.
  unfold weak_word_store,strong_word_store.
  destruct (Nat.eqb query address) eqn:Heq; auto.
  apply Nat.eqb_eq in Heq; subst; apply cell_join_left.
Qed.
Theorem weak_word_store_contains_new abstract address cell word :
  cell_gamma cell word -> cell_gamma (weak_word_store abstract address cell address) word.
Proof. unfold weak_word_store,strong_word_store; rewrite Nat.eqb_refl; apply cell_join_right. Qed.

Fixpoint weak_word_stores abstract addresses cell :=
  match addresses with
  | [] => abstract
  | address :: rest => weak_word_stores (weak_word_store abstract address cell) rest cell
  end.
Lemma weak_word_stores_preserve addresses abstract cell query word :
  cell_gamma (abstract query) word ->
  cell_gamma (weak_word_stores abstract addresses cell query) word.
Proof.
  revert abstract; induction addresses; simpl; intros; auto.
  apply IHaddresses; apply weak_word_store_preserves; assumption.
Qed.
Lemma weak_word_stores_contain_new addresses abstract cell address word :
  In address addresses -> cell_gamma cell word ->
  cell_gamma (weak_word_stores abstract addresses cell address) word.
Proof.
  revert abstract; induction addresses as [|head rest IH]; simpl; intros abstract Hin Hword;
    [contradiction|].
  destruct Hin as [Heq|Hin].
  - subst head; apply weak_word_stores_preserve, weak_word_store_contains_new; assumption.
  - apply IH; assumption.
Qed.
Theorem weak_word_stores_contains abstract concrete addresses cell address word :
  word_memory_gamma abstract concrete -> In address addresses -> cell_gamma cell word ->
  word_memory_gamma (weak_word_stores abstract addresses cell)
    (concrete_word_store concrete address word).
Proof.
  intros Hmemory Hin Hword query; unfold concrete_word_store.
  destruct (Nat.eqb query address) eqn:Heq.
  - apply Nat.eqb_eq in Heq; subst; apply weak_word_stores_contain_new; assumption.
  - apply weak_word_stores_preserve, Hmemory.
Qed.

Definition store_word_candidates abstract addresses cell : option abstract_word_memory :=
  match addresses with
  | [] => None
  | [address] => Some (strong_word_store abstract address cell)
  | _ => Some (weak_word_stores abstract addresses cell)
  end.
Theorem store_word_candidates_contains abstract concrete addresses cell result address word :
  store_word_candidates abstract addresses cell = Some result ->
  word_memory_gamma abstract concrete -> In address addresses -> cell_gamma cell word ->
  word_memory_gamma result (concrete_word_store concrete address word).
Proof.
  destruct addresses as [|head [|next rest]]; simpl; try discriminate.
  - intros Heq Hmemory [Heqaddr|Hfalse] Hword; [|contradiction].
    inversion Heq; subst; apply strong_word_store_contains; assumption.
  - intros Heq Hmemory Hin Hword; inversion Heq; subst.
    apply (weak_word_stores_contains abstract concrete (head :: next :: rest) cell address word); assumption.
Qed.

(* Byte addresses are checked before conversion to a word-array index. *)
Definition checked_word_index (lower upper byte_address : Z) : option nat :=
  if (0 <=? byte_address) && (byte_address <? word_modulus) &&
     Z.eqb (byte_address mod 4) 0 && (0 <=? lower) &&
     (lower <=? byte_address / 4) && (byte_address / 4 <=? upper)
  then Some (Z.to_nat (byte_address / 4)) else None.
Theorem checked_word_index_sound lower upper byte_address index :
  checked_word_index lower upper byte_address = Some index ->
  0 <= byte_address < word_modulus /\ byte_address mod 4 = 0 /\
  lower <= Z.of_nat index <= upper /\ byte_address = 4 * Z.of_nat index.
Proof.
  unfold checked_word_index; destruct (_ && _) eqn:H; [|discriminate].
  repeat rewrite Bool.andb_true_iff in H.
  repeat rewrite Z.leb_le in H; rewrite Z.ltb_lt,Z.eqb_eq in H.
  intros Heq; inversion Heq; subst.
  assert (0 <= byte_address / 4) by (apply Z.div_pos; lia).
  rewrite Z2Nat.id by lia.
  pose proof (Z.div_mod byte_address 4 ltac:(lia)); intuition lia.
Qed.

Print Assumptions store_word_candidates_contains.
Print Assumptions checked_word_index_sound.
