(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Mathematical bridge between the executable Stdlib Q/Z specifications and
   MathComp int/rat used for TU and optimal-basis reasoning.  Conversion and
   operator correctness reuse MathComp 2.6 algebra/binnums.v (CeCILL-B).
   Rocq 9's micromega RatDef.Q and Stdlib Q are distinct records; the field
   copying adapter below is proved to preserve their operations exactly.
   This module supplies semantic proofs, not new extracted runtime bindings. *)
From Stdlib Require Import ZArith QArith.
From mathcomp Require Import boot order ssralg ssrnum ssrint rat binnums.
Set Implicit Arguments.
Unset Strict Implicit.
Unset Printing Implicit Defensive.
Import Order.TTheory GRing.Theory Num.Theory.
Local Open Scope ring_scope.

Definition mc_int_of_Z := int_of_Z.
Definition mc_binary_Q (q : Q) : RatDef.Q := RatDef.Qmake (Qnum q) (Qden q).
Definition mc_rat_of_Q (q : Q) : rat := rat_of_Q (mc_binary_Q q).

Lemma mc_int_zero : mc_int_of_Z Z0 = 0. Proof. by []. Qed.
Lemma mc_int_one : mc_int_of_Z (Zpos xH) = 1. Proof. by []. Qed.
Lemma mc_int_add x y : mc_int_of_Z (Z.add x y) = mc_int_of_Z x + mc_int_of_Z y.
Proof. exact/eqP/ZintD. Qed.
Lemma mc_int_mul x y : mc_int_of_Z (Z.mul x y) = mc_int_of_Z x * mc_int_of_Z y.
Proof. exact/eqP/ZintM. Qed.
Lemma mc_int_opp x : mc_int_of_Z (Z.opp x) = - mc_int_of_Z x.
Proof. exact/eqP/ZintN. Qed.
Lemma mc_int_sub x y : mc_int_of_Z (Z.sub x y) = mc_int_of_Z x - mc_int_of_Z y.
Proof. exact/eqP/ZintB. Qed.
Lemma mc_int_eqb x y : Z.eqb x y = (mc_int_of_Z x == mc_int_of_Z y).
Proof. exact: Zint_eq. Qed.
Lemma mc_int_leb x y : Z.leb x y = (mc_int_of_Z x <= mc_int_of_Z y).
Proof. exact: Zint_le. Qed.
Theorem mc_int_eq x y : x = y <-> mc_int_of_Z x = mc_int_of_Z y.
Proof. rewrite -Z.eqb_eq mc_int_eqb.
  split; [exact: elimT eqP|exact: introT eqP]. Qed.
Theorem mc_int_le x y : Z.le x y <-> (mc_int_of_Z x <= mc_int_of_Z y).
Proof. by rewrite -Z.leb_le mc_int_leb. Qed.

Lemma mc_binary_add x y : mc_binary_Q (Qplus x y) = RatDef.Qplus (mc_binary_Q x) (mc_binary_Q y).
Proof. by case: x; case: y. Qed.
Lemma mc_binary_mul x y : mc_binary_Q (Qmult x y) = RatDef.Qmult (mc_binary_Q x) (mc_binary_Q y).
Proof. by case: x; case: y. Qed.
Lemma mc_binary_opp x : mc_binary_Q (Qopp x) = RatDef.Qopp (mc_binary_Q x).
Proof. by case: x. Qed.
Lemma mc_binary_inv x : mc_binary_Q (Qinv x) = RatDef.Qinv (mc_binary_Q x).
Proof. by case: x => [[]]. Qed.
Lemma mc_binary_eqb x y : Qeq_bool x y = RatDef.Qeq_bool (mc_binary_Q x) (mc_binary_Q y).
Proof. by case: x; case: y. Qed.
Lemma mc_binary_leb x y : Qle_bool x y = RatDef.Qle_bool (mc_binary_Q x) (mc_binary_Q y).
Proof. by case: x; case: y. Qed.

Lemma mc_rat_zero : mc_rat_of_Q (inject_Z Z0) = 0. Proof. by []. Qed.
Lemma mc_rat_one : mc_rat_of_Q (inject_Z (Zpos xH)) = 1. Proof. by []. Qed.
Theorem mc_rat_add x y : mc_rat_of_Q (Qplus x y) = mc_rat_of_Q x + mc_rat_of_Q y.
Proof. rewrite /mc_rat_of_Q mc_binary_add. exact/eqP/QratD. Qed.
Theorem mc_rat_mul x y : mc_rat_of_Q (Qmult x y) = mc_rat_of_Q x * mc_rat_of_Q y.
Proof. rewrite /mc_rat_of_Q mc_binary_mul. exact/eqP/QratM. Qed.
Theorem mc_rat_opp x : mc_rat_of_Q (Qopp x) = - mc_rat_of_Q x.
Proof. rewrite /mc_rat_of_Q mc_binary_opp. exact/eqP/QratN. Qed.
Theorem mc_rat_sub x y : mc_rat_of_Q (Qminus x y) = mc_rat_of_Q x - mc_rat_of_Q y.
Proof. by rewrite /Qminus mc_rat_add mc_rat_opp. Qed.
Theorem mc_rat_inv x : mc_rat_of_Q (Qinv x) = (mc_rat_of_Q x)^-1.
Proof. rewrite /mc_rat_of_Q mc_binary_inv. exact/eqP/QratV. Qed.
Theorem mc_rat_div x y : mc_rat_of_Q (Qdiv x y) = mc_rat_of_Q x / mc_rat_of_Q y.
Proof. by rewrite /Qdiv mc_rat_mul mc_rat_inv. Qed.
Theorem mc_rat_eqb x y : Qeq_bool x y = (mc_rat_of_Q x == mc_rat_of_Q y).
Proof. rewrite mc_binary_eqb. exact: Qrat_eq. Qed.
Theorem mc_rat_leb x y : Qle_bool x y = (mc_rat_of_Q x <= mc_rat_of_Q y).
Proof. rewrite mc_binary_leb. exact: Qrat_le. Qed.
Theorem mc_rat_eq x y : Qeq x y <-> mc_rat_of_Q x = mc_rat_of_Q y.
Proof.
  rewrite -Qeq_bool_iff mc_rat_eqb.
  split; [exact: elimT eqP|exact: introT eqP].
Qed.
Theorem mc_rat_le x y : Qle x y <-> (mc_rat_of_Q x <= mc_rat_of_Q y).
Proof. by rewrite -Qle_bool_iff mc_rat_leb. Qed.
Theorem mc_rat_inject_Z z : mc_rat_of_Q (inject_Z z) = (mc_int_of_Z z)%:~R.
Proof. by rewrite /mc_rat_of_Q /mc_binary_Q /rat_of_Q /= divr1. Qed.

Definition mc_Z_of_int (i : int) : Z :=
  match i with Posz n => Z.of_nat n | Negz n => Z.opp (Z.of_nat n.+1) end.

Lemma mc_int_of_nat n : mc_int_of_Z (Z.of_nat n) = n%:Z.
Proof.
elim: n => [//|n IH].
rewrite Nat2Z.inj_succ -Z.add_1_r mc_int_add IH mc_int_one.
by rewrite -PoszD addn1.
Qed.

Theorem mc_int_Z_roundtrip i : mc_int_of_Z (mc_Z_of_int i) = i.
Proof.
by case: i => n; rewrite /mc_Z_of_int ?mc_int_opp mc_int_of_nat.
Qed.
Theorem mc_Z_int_roundtrip z : mc_Z_of_int (mc_int_of_Z z) = z.
Proof.
case: z => [//|p|p]; rewrite /mc_int_of_Z /int_of_Z /mc_Z_of_int.
- exact: positive_nat_Z.
- by rewrite prednK ?Pos_to_nat_gt0 // positive_nat_Z.
Qed.
Theorem mc_Z_add x y : mc_Z_of_int (x + y) = Z.add (mc_Z_of_int x) (mc_Z_of_int y).
Proof. apply/(proj2 (mc_int_eq _ _)). by rewrite mc_int_add !mc_int_Z_roundtrip. Qed.
Theorem mc_Z_mul x y : mc_Z_of_int (x * y) = Z.mul (mc_Z_of_int x) (mc_Z_of_int y).
Proof. apply/(proj2 (mc_int_eq _ _)). by rewrite mc_int_mul !mc_int_Z_roundtrip. Qed.
Theorem mc_Z_opp x : mc_Z_of_int (- x) = Z.opp (mc_Z_of_int x).
Proof. apply/(proj2 (mc_int_eq _ _)). by rewrite mc_int_opp !mc_int_Z_roundtrip. Qed.
Theorem mc_Z_le x y : Z.le (mc_Z_of_int x) (mc_Z_of_int y) <-> (x <= y).
Proof. by rewrite mc_int_le !mc_int_Z_roundtrip. Qed.

Definition mc_Q_of_rat (r : rat) : Q :=
  Qdiv (inject_Z (mc_Z_of_int (numq r))) (inject_Z (mc_Z_of_int (denq r))).

Theorem mc_rat_Q_roundtrip r : mc_rat_of_Q (mc_Q_of_rat r) = r.
Proof.
by rewrite /mc_Q_of_rat mc_rat_div !mc_rat_inject_Z !mc_int_Z_roundtrip divq_num_den.
Qed.
Theorem mc_Q_rat_roundtrip q : Qeq (mc_Q_of_rat (mc_rat_of_Q q)) q.
Proof. apply/(proj2 (mc_rat_eq _ _)). exact: mc_rat_Q_roundtrip. Qed.
Theorem mc_Q_add x y : Qeq (mc_Q_of_rat (x + y)) (Qplus (mc_Q_of_rat x) (mc_Q_of_rat y)).
Proof. apply/(proj2 (mc_rat_eq _ _)). by rewrite mc_rat_add !mc_rat_Q_roundtrip. Qed.
Theorem mc_Q_mul x y : Qeq (mc_Q_of_rat (x * y)) (Qmult (mc_Q_of_rat x) (mc_Q_of_rat y)).
Proof. apply/(proj2 (mc_rat_eq _ _)). by rewrite mc_rat_mul !mc_rat_Q_roundtrip. Qed.
Theorem mc_Q_opp x : Qeq (mc_Q_of_rat (- x)) (Qopp (mc_Q_of_rat x)).
Proof. apply/(proj2 (mc_rat_eq _ _)). by rewrite mc_rat_opp !mc_rat_Q_roundtrip. Qed.
Theorem mc_Q_sub x y : Qeq (mc_Q_of_rat (x - y)) (Qminus (mc_Q_of_rat x) (mc_Q_of_rat y)).
Proof. apply/(proj2 (mc_rat_eq _ _)). by rewrite mc_rat_sub !mc_rat_Q_roundtrip. Qed.
Theorem mc_Q_inv x : Qeq (mc_Q_of_rat x^-1) (Qinv (mc_Q_of_rat x)).
Proof. apply/(proj2 (mc_rat_eq _ _)). by rewrite mc_rat_inv !mc_rat_Q_roundtrip. Qed.
Theorem mc_Q_div x y : Qeq (mc_Q_of_rat (x / y)) (Qdiv (mc_Q_of_rat x) (mc_Q_of_rat y)).
Proof. apply/(proj2 (mc_rat_eq _ _)). by rewrite mc_rat_div !mc_rat_Q_roundtrip. Qed.
Theorem mc_Q_le x y : Qle (mc_Q_of_rat x) (mc_Q_of_rat y) <-> (x <= y).
Proof. by rewrite mc_rat_le !mc_rat_Q_roundtrip. Qed.
Theorem mc_Q_eq x y : Qeq (mc_Q_of_rat x) (mc_Q_of_rat y) <-> x = y.
Proof. by rewrite mc_rat_eq !mc_rat_Q_roundtrip. Qed.
Theorem mc_Q_integer i : Qeq (mc_Q_of_rat i%:~R) (inject_Z (mc_Z_of_int i)).
Proof. apply/(proj2 (mc_rat_eq _ _)). by rewrite mc_rat_inject_Z mc_int_Z_roundtrip mc_rat_Q_roundtrip. Qed.

Theorem mc_rat_lt x y : Qlt x y <-> (mc_rat_of_Q x < mc_rat_of_Q y).
Proof.
split.
- move=> H; rewrite ltNge; apply/negP=> Hle.
  exact: (Qlt_not_le x y H ((proj2 (mc_rat_le y x)) Hle)).
- rewrite ltNge => /negP H. apply: Qnot_le_lt => Hle.
  exact: (H ((proj1 (mc_rat_le y x)) Hle)).
Qed.
Theorem mc_Q_lt x y : Qlt (mc_Q_of_rat x) (mc_Q_of_rat y) <-> (x < y).
Proof. by rewrite mc_rat_lt !mc_rat_Q_roundtrip. Qed.

(* The normalized MathComp integer predicate corresponds exactly to existence
   of a Stdlib integer representative; rational witnesses remain unrestricted. *)
Theorem mc_rat_integral_iff q :
  (exists z : Z, Qeq q (inject_Z z)) <->
  (exists i : int, mc_rat_of_Q q = i%:~R).
Proof.
split.
- move=> [z /((proj1 (mc_rat_eq _ _))) H].
  exists (mc_int_of_Z z). by rewrite H mc_rat_inject_Z.
- move=> [i Hi]. exists (mc_Z_of_int i).
  apply/(proj2 (mc_rat_eq _ _)). by rewrite Hi mc_rat_inject_Z mc_int_Z_roundtrip.
Qed.

Print Assumptions mc_rat_eq.
Print Assumptions mc_rat_le.
Print Assumptions mc_rat_Q_roundtrip.
Print Assumptions mc_Q_rat_roundtrip.
Print Assumptions mc_rat_integral_iff.
