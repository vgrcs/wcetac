(* SPDX-License-Identifier: BSD-3-Clause
   Direct reuse of Stdlib EnvRing's verified normalizer and polynomial equality.
   Stdlib retains its LGPL-2.1 license; no library implementation copied. *)
From Stdlib Require Import List ZArith Bool EnvRing InitialRing.
From WcetProof Require Import RegisterIdentity AssemblyPolynomial AssemblyPolynomialRewrite.
Open Scope Z_scope.
Definition polynomial_z_morphism : ring_morph 0 1 Z.add Z.mul Z.sub Z.opp (@eq Z)
 0 1 Z.add Z.mul Z.sub Z.opp Z.eqb (fun x : Z => x).
Proof. constructor; intros; try reflexivity; now apply Z.eqb_eq. Qed.
Definition polynomial_z_almost_ring := Rth_ARth Zsth Zeqe Zth.
Fixpoint polynomial_reify e : EnvRing.PExpr Z := match e with
| PolyConstant z => PEc z
| PolyRegister r => PEX (Pos.of_nat (S (register_key r)))
| PolyAdd a b => PEadd (polynomial_reify a) (polynomial_reify b)
| PolyMultiply a b => PEmul (polynomial_reify a) (polynomial_reify b) end.
Definition polynomial_environment (regs : register_file Z) :=
 fun p : positive => regs (Nat.pred (Pos.to_nat p)).
Definition polynomial_normalize e :=
 EnvRing.norm_aux 0 1 Z.add Z.mul Z.sub Z.opp Z.eqb (polynomial_reify e).
Definition polynomial_identity_check a b := EnvRing.Peq Z.eqb (polynomial_normalize a) (polynomial_normalize b).
Lemma polynomial_reify_sound e regs :
 @EnvRing.PEeval Z Z.add Z.mul Z.sub Z.opp Z (fun x=>x) Z Z.of_N Z.pow
 (polynomial_environment regs) (polynomial_reify e) = polynomial_eval e regs.
Proof. induction e; cbn; try (rewrite IHe1,IHe2; reflexivity); [reflexivity|destruct r; reflexivity]. Qed.
Theorem polynomial_identity_check_sound a b : polynomial_identity_check a b=true ->
 forall regs, polynomial_eval a regs=polynomial_eval b regs.
Proof.
 intros H regs; rewrite <- !polynomial_reify_sound.
 rewrite (@EnvRing.norm_aux_spec Z 0 1 Z.add Z.mul Z.sub Z.opp eq Zsth Zeqe polynomial_z_almost_ring
 Z 0 1 Z.add Z.mul Z.sub Z.opp Z.eqb (fun x=>x) polynomial_z_morphism
 Z Z.of_N Z.pow Zpower_theory).
 rewrite (@EnvRing.norm_aux_spec Z 0 1 Z.add Z.mul Z.sub Z.opp eq Zsth Zeqe polynomial_z_almost_ring
 Z 0 1 Z.add Z.mul Z.sub Z.opp Z.eqb (fun x=>x) polynomial_z_morphism
 Z Z.of_N Z.pow Zpower_theory).
 eapply (@EnvRing.Peq_ok Z 0 1 Z.add Z.mul Z.sub Z.opp eq Zsth Zeqe
 Z 0 1 Z.add Z.mul Z.sub Z.opp Z.eqb (fun x=>x) polynomial_z_morphism); exact H.
Qed.
Definition polynomial_rewrite_identity_check before after charge witness :=
 polynomial_identity_check before (PolyAdd (PolyAdd after (PolyConstant charge)) (rewrite_polynomial witness)).
Theorem polynomial_rewrite_identity_check_sound before after charge witness :
 polynomial_rewrite_identity_check before after charge witness=true ->
 polynomial_rewrite_identity before after charge witness.
Proof. intro H; exact (polynomial_identity_check_sound _ _ H). Qed.
