(* SPDX-License-Identifier: BSD-3-Clause
   Adapted Pastis rewrite-function method (CAV 2017, sections 5 and 8).
   Independent interval/product subset; no upstream source imported.
   Algebraic identities are Rocq proof objects, not trusted Boolean answers. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues
 AssemblyAffinePotential AssemblyPolynomial.
Open Scope Z_scope.
Inductive polynomial_rewrite :=
| RewriteInterval (e : polynomial)
| RewriteOne
| RewriteProduct (a b : polynomial_rewrite)
| RewriteSum (a b : polynomial_rewrite)
| RewriteScale (coefficient : Z) (a : polynomial_rewrite).
Fixpoint rewrite_polynomial w := match w with
| RewriteInterval e => e
| RewriteOne => PolyConstant 1
| RewriteProduct a b => PolyMultiply (rewrite_polynomial a) (rewrite_polynomial b)
| RewriteSum a b => PolyAdd (rewrite_polynomial a) (rewrite_polynomial b)
| RewriteScale c a => PolyMultiply (PolyConstant c) (rewrite_polynomial a) end.
Fixpoint polynomial_rewrite_check a w := match w with
| RewriteInterval e => polynomial_valid e &&
   (0<=?fst (polynomial_bounds e (value_registers a)))
| RewriteOne => true
| RewriteProduct u v | RewriteSum u v =>
   polynomial_rewrite_check a u && polynomial_rewrite_check a v
| RewriteScale c u => (0<=?c) && polynomial_rewrite_check a u end.
Theorem polynomial_rewrite_sound a w s :
 polynomial_rewrite_check a w=true -> value_gamma a s ->
 0<=polynomial_eval (rewrite_polynomial w) (loop_registers s).
Proof.
 intros Hcheck Hg; induction w; cbn in *.
 - apply andb_true_iff in Hcheck as [Hv Hl]; apply Z.leb_le in Hl.
   pose proof (polynomial_bounds_sound _ _ _ Hv Hg); lia.
 - lia.
 - apply andb_true_iff in Hcheck as [Hu Hv]; specialize (IHw1 Hu); specialize (IHw2 Hv); nia.
 - apply andb_true_iff in Hcheck as [Hu Hv]; specialize (IHw1 Hu); specialize (IHw2 Hv); lia.
 - apply andb_true_iff in Hcheck as [Hc Hu]; apply Z.leb_le in Hc; specialize (IHw Hu); nia.
Qed.
(* The identity is discharged by the existing Rocq ring procedure. Its proof
   remains in Prop; extraction cannot turn it into an evidence admission test. *)
Definition polynomial_rewrite_identity before after charge witness :=
 forall regs, polynomial_eval before regs = polynomial_eval after regs + charge +
   polynomial_eval (rewrite_polynomial witness) regs.
Theorem polynomial_weakening_sound a before after charge witness s :
 polynomial_rewrite_identity before after charge witness ->
 polynomial_rewrite_check a witness=true -> value_gamma a s ->
 polynomial_eval after (loop_registers s)+charge<=polynomial_eval before (loop_registers s).
Proof.
 intros Hid Hcheck Hg; specialize (Hid (loop_registers s)).
 pose proof (polynomial_rewrite_sound _ _ _ Hcheck Hg); lia.
Qed.
Definition polynomial_shift_expression rn k := PolyAdd (PolyRegister rn) (PolyConstant k).
Lemma polynomial_nonwrap_substitution a e rd rn k s :
 value_gamma a s -> loop_regular rn=true -> affine_nonwrap a rn k=true ->
 polynomial_eval e (register_write (loop_registers s) rd
   (word_wrap (register_read (loop_registers s) rn+k))) =
 polynomial_eval (polynomial_substitute e rd (polynomial_shift_expression rn k)) (loop_registers s).
Proof.
 intros Hg Hr Hw; rewrite polynomial_substitute_sound; unfold polynomial_shift_expression; cbn.
 assert (Hrange : word_minimum<=register_read (loop_registers s) rn+k<=word_maximum).
 { destruct Hg as [_ [_ Hg]]; unfold loop_regular in Hr; apply Nat.ltb_lt in Hr.
   specialize (Hg _ Hr); unfold affine_nonwrap in Hw; apply andb_true_iff in Hw as [Hl Hu].
   apply Z.leb_le in Hl,Hu; unfold register_read,interval_gamma in *; lia. }
 now rewrite (word_wrap_signed_identity _ Hrange).
Qed.
Theorem polynomial_word_update_weakening a before after charge witness rd rn k s :
 polynomial_rewrite_identity before
   (polynomial_substitute after rd (polynomial_shift_expression rn k)) charge witness ->
 polynomial_rewrite_check a witness=true -> value_gamma a s ->
 loop_regular rn=true -> affine_nonwrap a rn k=true ->
 polynomial_eval after (register_write (loop_registers s) rd
   (word_wrap (register_read (loop_registers s) rn+k))) + charge <=
 polynomial_eval before (loop_registers s).
Proof.
 intros Hid Hcheck Hg Hr Hw; rewrite (polynomial_nonwrap_substitution _ _ _ _ _ _ Hg Hr Hw).
 eapply polynomial_weakening_sound; eauto.
Qed.

Theorem polynomial_add_step_weakening program a before after charge witness rd rn k s t :
 program (value_pc a)=Some (LoopAdd rd rn k) ->
 polynomial_rewrite_identity before
   (polynomial_substitute after rd (polynomial_shift_expression rn k)) charge witness ->
 polynomial_rewrite_check a witness=true -> value_gamma a s ->
 affine_nonwrap a rn k=true -> loop_step program s t ->
 polynomial_eval after (loop_registers t)+charge<=polynomial_eval before (loop_registers s).
Proof.
 intros Hi Hid Hcheck Hg Hw Hstep.
 unfold loop_step,loop_next in Hstep; rewrite (proj1 Hg),Hi in Hstep.
 destruct (loop_regular rd && loop_regular rn) eqn:E; [|discriminate].
 inversion Hstep; subst t; cbn; apply andb_true_iff in E as [Hd Hr].
 eapply polynomial_word_update_weakening; eauto.
Qed.
Theorem polynomial_sub_step_weakening program a before after charge witness rd rn k s t :
 program (value_pc a)=Some (LoopSub rd rn k) ->
 polynomial_rewrite_identity before
   (polynomial_substitute after rd (polynomial_shift_expression rn (-k))) charge witness ->
 polynomial_rewrite_check a witness=true -> value_gamma a s ->
 affine_nonwrap a rn (-k)=true -> loop_step program s t ->
 polynomial_eval after (loop_registers t)+charge<=polynomial_eval before (loop_registers s).
Proof.
 intros Hi Hid Hcheck Hg Hw Hstep.
 unfold loop_step,loop_next in Hstep; rewrite (proj1 Hg),Hi in Hstep.
 destruct (loop_regular rd && loop_regular rn) eqn:E; [|discriminate].
 inversion Hstep; subst t; cbn; apply andb_true_iff in E as [Hd Hr].
 replace (register_read (loop_registers s) rn-k) with
   (register_read (loop_registers s) rn+ -k) by lia.
 eapply polynomial_word_update_weakening; eauto.
Qed.
