(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import ZArith QArith.
From mathcomp Require Import boot order ssralg ssrnum ssrint rat.
From WcetProof Require Import MathCompBridge.
Import Order.TTheory GRing.Theory Num.Theory.
Local Open Scope ring_scope.

Example mc_fraction_encoding_independent :
  mc_rat_of_Q (Qmake (Zneg 6) 4) = mc_rat_of_Q (Qmake (Zneg 3) 2).
Proof. apply/(proj1 (mc_rat_eq _ _)). by []. Qed.
Example mc_fraction_arithmetic_exact :
  mc_rat_of_Q (Qmake (Zpos 1) 10) + mc_rat_of_Q (Qmake (Zpos 2) 10) =
  mc_rat_of_Q (Qmake (Zpos 3) 10).
Proof. rewrite -mc_rat_add. apply/(proj1 (mc_rat_eq _ _)). by []. Qed.
Example mc_fractional_values_are_supported :
  mc_rat_of_Q (Qmake (Zpos 3) 2) = (3 : rat) / 2.
Proof. by []. Qed.
Example mc_negative_integer_roundtrip :
  mc_Z_of_int (mc_int_of_Z (Zneg 17)) = Zneg 17.
Proof. exact: mc_Z_int_roundtrip. Qed.
Example mc_negative_fraction_order :
  mc_rat_of_Q (Qmake (Zneg 3) 2) < mc_rat_of_Q (Qmake (Zneg 1) 2).
Proof. apply/(proj1 (mc_rat_lt _ _)). by []. Qed.
Example mc_fraction_reverse_roundtrip :
  Qeq (mc_Q_of_rat (mc_rat_of_Q (Qmake (Zpos 29) 7))) (Qmake (Zpos 29) 7).
Proof. exact: mc_Q_rat_roundtrip. Qed.

(* No fixed-width truncation is inserted.  The generic roundtrip theorem
   handles this value without evaluating a unary MathComp representation. *)
Example mc_large_integer_preserved :
  mc_Z_of_int (mc_int_of_Z (Zpos 9007199254740993)) = Zpos 9007199254740993.
Proof. exact: mc_Z_int_roundtrip. Qed.
Example mc_integral_optimum_can_be_transported q i :
  mc_rat_of_Q q = i%:~R -> exists z, Qeq q (inject_Z z).
Proof. move=> Hi. apply/(proj2 (mc_rat_integral_iff q)). by exists i. Qed.

Print Assumptions mc_fraction_encoding_independent.
Print Assumptions mc_large_integer_preserved.
Print Assumptions mc_integral_optimum_can_be_transported.
