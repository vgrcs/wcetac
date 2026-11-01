(* BSD-3-Clause; see formal/LICENSE.
   Representation lemmas for exact numerical extraction.

   Both [nat] and [Z] are extracted to Zarith integers. A represented [nat]
   is nonnegative. These lemmas characterize the native operations required
   to replace structural conversions and comparisons; they do not verify
   the OCaml compiler, Zarith implementation, or extraction engine.

   Required additional mappings beyond Stdlib's BigInt extraction:
     Z.of_nat : identity on the nonnegative representation of nat;
     Z.to_nat : maximum with zero.
   Nat.leb is already mapped through the Compare_dec.leb alias in the
   current extraction; Nat.ltb is native successor followed by that test.
   Explicit native comparison mappings are valid by the lemmas below.
   The Uint63 conversion guard is essential: conversion alone is modulo
   2^63 and must never silently reinterpret an unbounded certificate index. *)
From Stdlib Require Import Arith ZArith Bool Lia QArith Uint63.
Open Scope Z_scope.

Definition numerical_nat_representation (n : nat) (z : Z) : Prop := Z.of_nat n = z.

Theorem numerical_nat_representation_nonnegative n z :
  numerical_nat_representation n z -> 0 <= z.
Proof. unfold numerical_nat_representation. intros <-. apply Nat2Z.is_nonneg. Qed.

Theorem numerical_nat_representation_unique n m z :
  numerical_nat_representation n z -> numerical_nat_representation m z -> n = m.
Proof. unfold numerical_nat_representation; intros; lia. Qed.

Theorem numerical_Z_to_nat_representation z :
  Z.of_nat (Z.to_nat z) = Z.max 0 z.
Proof.
  destruct (Z_le_gt_dec 0 z).
  - rewrite Z2Nat.id by assumption. rewrite Z.max_r by assumption. reflexivity.
  - rewrite Z.max_l by lia. destruct z; simpl in *; lia.
Qed.

Theorem numerical_nat_Z_roundtrip n : Z.to_nat (Z.of_nat n) = n.
Proof. apply Nat2Z.id. Qed.

Theorem numerical_Z_nat_roundtrip z : 0 <= z -> Z.of_nat (Z.to_nat z) = z.
Proof. apply Z2Nat.id. Qed.

Theorem numerical_native_nat_to_Z n z :
  numerical_nat_representation n z -> z = Z.of_nat n.
Proof. unfold numerical_nat_representation; intros; symmetry; assumption. Qed.

Theorem numerical_native_Z_to_nat z :
  numerical_nat_representation (Z.to_nat z) (Z.max 0 z).
Proof. apply numerical_Z_to_nat_representation. Qed.

Theorem numerical_nat_successor n : Z.of_nat (S n) = Z.of_nat n + 1.
Proof. lia. Qed.

Theorem numerical_nat_add n m :
  Z.of_nat (n + m)%nat = Z.of_nat n + Z.of_nat m.
Proof. apply Nat2Z.inj_add. Qed.

Theorem numerical_nat_multiply n m :
  Z.of_nat (n * m)%nat = Z.of_nat n * Z.of_nat m.
Proof. apply Nat2Z.inj_mul. Qed.

Theorem numerical_nat_subtract n m :
  Z.of_nat (n - m)%nat = Z.max 0 (Z.of_nat n - Z.of_nat m).
Proof.
  destruct (le_dec m n).
  - rewrite Nat2Z.inj_sub by assumption. rewrite Z.max_r by lia. reflexivity.
  - replace (n - m)%nat with 0%nat by lia. rewrite Z.max_l by lia. reflexivity.
Qed.

Theorem numerical_nat_leb n m :
  Nat.leb n m = Z.leb (Z.of_nat n) (Z.of_nat m).
Proof.
  destruct (Nat.leb n m) eqn:Hnat, (Z.leb (Z.of_nat n) (Z.of_nat m)) eqn:Hz;
    try reflexivity;
    apply Nat.leb_le in Hnat || apply Nat.leb_gt in Hnat;
    apply Z.leb_le in Hz || apply Z.leb_gt in Hz; lia.
Qed.

Theorem numerical_nat_ltb n m :
  Nat.ltb n m = Z.ltb (Z.of_nat n) (Z.of_nat m).
Proof.
  destruct (Nat.ltb n m) eqn:Hnat, (Z.ltb (Z.of_nat n) (Z.of_nat m)) eqn:Hz;
    try reflexivity;
    apply Nat.ltb_lt in Hnat || apply Nat.ltb_ge in Hnat;
    apply Z.ltb_lt in Hz || apply Z.ltb_ge in Hz; lia.
Qed.

Theorem numerical_nat_eqb n m :
  Nat.eqb n m = Z.eqb (Z.of_nat n) (Z.of_nat m).
Proof.
  destruct (Nat.eqb n m) eqn:Hnat, (Z.eqb (Z.of_nat n) (Z.of_nat m)) eqn:Hz;
    try reflexivity;
    apply Nat.eqb_eq in Hnat || apply Nat.eqb_neq in Hnat;
    apply Z.eqb_eq in Hz || apply Z.eqb_neq in Hz; lia.
Qed.

Definition numerical_index_valid (z : Z) : bool := Z.leb 0 z && Z.ltb z Uint63.wB.

Theorem numerical_index_valid_spec z :
  numerical_index_valid z = true <-> 0 <= z < Uint63.wB.
Proof.
  unfold numerical_index_valid. rewrite andb_true_iff, Z.leb_le, Z.ltb_lt. tauto.
Qed.

Definition numerical_index_of_Z (z : Z) : option Uint63.int :=
  if numerical_index_valid z then Some (Uint63.of_Z z) else None.

Theorem numerical_index_of_Z_exact z i :
  numerical_index_of_Z z = Some i ->
  0 <= z < Uint63.wB /\ Uint63.to_Z i = z.
Proof.
  unfold numerical_index_of_Z. destruct (numerical_index_valid z) eqn:Hvalid;
    [|discriminate].
  intros Hi. inversion Hi; subst. apply numerical_index_valid_spec in Hvalid.
  split; [exact Hvalid|]. rewrite Uint63.of_Z_spec. apply Z.mod_small; exact Hvalid.
Qed.

Theorem numerical_index_of_Z_complete z :
  0 <= z < Uint63.wB -> numerical_index_of_Z z = Some (Uint63.of_Z z).
Proof.
  intros H. apply numerical_index_valid_spec in H.
  unfold numerical_index_of_Z; rewrite H; reflexivity.
Qed.

Theorem numerical_index_roundtrip i :
  numerical_index_of_Z (Uint63.to_Z i) = Some i.
Proof.
  rewrite numerical_index_of_Z_complete by apply Uint63.to_Z_bounded.
  rewrite Uint63.of_to_Z; reflexivity.
Qed.

Theorem numerical_nat_index_exact n i :
  numerical_index_of_Z (Z.of_nat n) = Some i ->
  Z.to_nat (Uint63.to_Z i) = n.
Proof.
  intros H. apply numerical_index_of_Z_exact in H as [_ H].
  rewrite H, Nat2Z.id; reflexivity.
Qed.

Theorem numerical_index_rejects_negative z :
  z < 0 -> numerical_index_of_Z z = None.
Proof.
  intros H. unfold numerical_index_of_Z, numerical_index_valid.
  assert (Z.leb 0 z = false) as Hfalse by (apply Z.leb_gt; lia).
  rewrite Hfalse; reflexivity.
Qed.

Theorem numerical_index_rejects_overflow z :
  Uint63.wB <= z -> numerical_index_of_Z z = None.
Proof.
  intros H. unfold numerical_index_of_Z, numerical_index_valid.
  assert (Z.ltb z Uint63.wB = false) as Hfalse by (apply Z.ltb_ge; lia).
  rewrite Hfalse, andb_false_r; reflexivity.
Qed.

(* Exact fraction constructors require a genuinely positive denominator.
   No reduction of fractions or floating-point conversion is involved. *)
Definition numerical_rational_of_pair (numerator denominator : Z) : option Q :=
  if Z.ltb 0 denominator
  then Some (numerator # Z.to_pos denominator)%Q
  else None.

Theorem numerical_rational_of_pair_exact numerator denominator q :
  numerical_rational_of_pair numerator denominator = Some q ->
  0 < denominator /\ Qnum q = numerator /\ Z.pos (Qden q) = denominator.
Proof.
  unfold numerical_rational_of_pair.
  destruct (Z.ltb 0 denominator) eqn:Hpositive; [|discriminate].
  intros Hq. inversion Hq; subst. apply Z.ltb_lt in Hpositive.
  split; [exact Hpositive|split; [reflexivity|]]. simpl.
  apply Z2Pos.id; assumption.
Qed.

Theorem numerical_rational_positive_denominator q : 0 < Z.pos (Qden q).
Proof. destruct q; simpl; lia. Qed.
