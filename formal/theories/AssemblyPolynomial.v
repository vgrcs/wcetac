(* SPDX-License-Identifier: BSD-3-Clause
   Integer polynomial evidence; interval checking does not change the value domain.
   Substitution denotes integer expressions, not unchecked Word32 execution. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues.
Import ListNotations.
Open Scope Z_scope.
Inductive polynomial :=
| PolyConstant (z : Z)
| PolyRegister (r : register_name)
| PolyAdd (a b : polynomial)
| PolyMultiply (a b : polynomial).
Fixpoint polynomial_eval e (regs : register_file Z) : Z := match e with
| PolyConstant z => z | PolyRegister r => register_read regs r
| PolyAdd a b => polynomial_eval a regs + polynomial_eval b regs
| PolyMultiply a b => polynomial_eval a regs * polynomial_eval b regs end.
Fixpoint polynomial_valid e := match e with
| PolyConstant _ => true | PolyRegister r => loop_regular r
| PolyAdd a b | PolyMultiply a b => polynomial_valid a && polynomial_valid b end.
Fixpoint polynomial_substitute e r replacement := match e with
| PolyConstant z => PolyConstant z
| PolyRegister s => if register_eqb r s then replacement else PolyRegister s
| PolyAdd a b => PolyAdd (polynomial_substitute a r replacement) (polynomial_substitute b r replacement)
| PolyMultiply a b => PolyMultiply (polynomial_substitute a r replacement) (polynomial_substitute b r replacement) end.
Theorem polynomial_substitute_sound e r replacement regs :
 polynomial_eval (polynomial_substitute e r replacement) regs =
 polynomial_eval e (register_write regs r (polynomial_eval replacement regs)).
Proof.
 induction e; cbn; try (rewrite IHe1,IHe2; reflexivity); [reflexivity|].
 destruct (register_eqb r r0) eqn:E.
 - apply register_eqb_spec in E; now rewrite (register_write_alias _ _ _ _ _ E).
 - rewrite register_write_distinct; [reflexivity|]. intro H; apply register_eqb_spec in H; congruence.
Qed.
Definition polynomial_product_bounds (a b : Z*Z) :=
 let '(l,h):=a in let '(u,v):=b in
 (Z.min (Z.min (l*u) (l*v)) (Z.min (h*u) (h*v)),
  Z.max (Z.max (l*u) (l*v)) (Z.max (h*u) (h*v))).
Lemma polynomial_product_bounds_sound a b x y :
 fst a<=x<=snd a -> fst b<=y<=snd b ->
 fst (polynomial_product_bounds a b)<=x*y<=snd (polynomial_product_bounds a b).
Proof.
 destruct a as [l h], b as [u v]; cbn; intros Hx Hy.
 set (low:=Z.min (Z.min (l*u) (l*v)) (Z.min (h*u) (h*v))).
 set (high:=Z.max (Z.max (l*u) (l*v)) (Z.max (h*u) (h*v))).
 assert (Hl : low<=l*u /\ low<=l*v /\ low<=h*u /\ low<=h*v).
 { unfold low; repeat split; eapply Z.le_trans; [apply Z.le_min_l|apply Z.le_min_l|apply Z.le_min_l|apply Z.le_min_r|apply Z.le_min_r|apply Z.le_min_l|apply Z.le_min_r|apply Z.le_min_r]. }
 assert (Hh : l*u<=high /\ l*v<=high /\ h*u<=high /\ h*v<=high).
 { unfold high; repeat split; eapply Z.le_trans; [apply Z.le_max_l|apply Z.le_max_l|apply Z.le_max_r|apply Z.le_max_l|apply Z.le_max_l|apply Z.le_max_r|apply Z.le_max_r|apply Z.le_max_r]. }
 destruct (Z_le_dec 0 x); destruct (Z_le_dec 0 u); destruct (Z_le_dec 0 v); nia.
Qed.
Fixpoint polynomial_bounds e (regs : register_file signed_interval) : Z*Z := match e with
| PolyConstant z => (z,z)
| PolyRegister r => (interval_lower (register_read regs r),interval_upper (register_read regs r))
| PolyAdd a b => let x:=polynomial_bounds a regs in let y:=polynomial_bounds b regs in (fst x+fst y,snd x+snd y)
| PolyMultiply a b => polynomial_product_bounds (polynomial_bounds a regs) (polynomial_bounds b regs) end.
Theorem polynomial_bounds_sound e a s : polynomial_valid e=true -> value_gamma a s ->
 fst (polynomial_bounds e (value_registers a))<=polynomial_eval e (loop_registers s)<=
 snd (polynomial_bounds e (value_registers a)).
Proof.
 intros Hv Hg; induction e; cbn in *.
 - lia.
 - destruct Hg as [_ [_ Hg]]; change ((register_key r <? 15)%nat=true) in Hv; apply Nat.ltb_lt in Hv.
   specialize (Hg _ Hv); unfold register_read; exact (proj2 Hg).
 - apply andb_true_iff in Hv as [Ha Hb]; specialize (IHe1 Ha); specialize (IHe2 Hb); lia.
 - apply andb_true_iff in Hv as [Ha Hb]; apply polynomial_product_bounds_sound; auto.
Qed.
Definition polynomial_forms := list (Z*polynomial).
Fixpoint polynomial_at (forms : polynomial_forms) pc := match forms with
| [] => PolyConstant 0 | (p,e)::rest => if pc=?p then e else polynomial_at rest pc end.
Definition polynomial_forms_valid (forms : polynomial_forms) := forallb (fun pe => polynomial_valid (snd pe)) forms.
Lemma polynomial_at_valid forms pc : polynomial_forms_valid forms=true -> polynomial_valid (polynomial_at forms pc)=true.
Proof.
 induction forms as [|[p e] rest IH]; cbn; [auto|].
 unfold polynomial_forms_valid in *; cbn; rewrite andb_true_iff; intros [He Hr].
 destruct (pc=?p); auto.
Qed.
