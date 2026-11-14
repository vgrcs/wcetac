(* SPDX-License-Identifier: BSD-3-Clause
   Adapters from existing executable Word32 interval operations to the
   semantic hull adjunction. No analyzer/consumer behavior changes. *)
From Stdlib Require Import ZArith Lia.
From WcetProof Require Import Word32 WordIntervalDomain AssemblyValues AssemblyBackward.
Open Scope Z_scope.
Lemma assembly_interval_lift_gamma a x :
 word_interval_gamma (word_interval_lift a) x <-> backward_interval_gamma a x.
Proof. destruct a; reflexivity. Qed.
Definition assembly_interval_normalize a := value_clip a word_minimum word_maximum.
Theorem assembly_interval_normalize_exact a :
 word_interval_equiv (word_interval_lift (assembly_interval_normalize a)) (word_interval_embed a).
Proof.
 intro x; unfold assembly_interval_normalize; rewrite assembly_interval_lift_gamma,backward_interval_exact.
 split; [tauto|intro H; split; [exact H|exact (proj1 H)]].
Qed.
Theorem assembly_interval_clip_adjunction a lo hi :
 word_interval_equiv
 (word_interval_alpha (fun x => interval_gamma a x /\ lo<=x<=hi))
 (word_interval_lift (value_clip a lo hi)).
Proof.
 intro x; split.
 - intro H; apply word_interval_closed.
   apply (interval_hull_monotone (fun y => interval_gamma a y /\ lo<=y<=hi)
     (word_interval_gamma (word_interval_lift (value_clip a lo hi)))); [|exact H].
   intros y Hy; apply assembly_interval_lift_gamma,backward_interval_exact,Hy.
 - intro H; apply interval_hull_contains.
   + intros y [Hy _]; exact (proj1 Hy).
   + apply backward_interval_exact,assembly_interval_lift_gamma,H.
Qed.
Theorem assembly_interval_shift_sound a k :
 word_interval_le
 (word_interval_alpha (fun y => exists x, interval_gamma a x /\ y=word_wrap (x+k)))
 (word_interval_embed (value_shift a k)).
Proof.
 apply word_interval_alpha_best.
 - intros y [x [_ ->]]; apply word_wrap_range.
 - intros y [x [Hx ->]]; now apply value_shift_sound.
Qed.
Theorem assembly_interval_normalized_wf a b : assembly_interval_normalize a=Some b -> interval_well_formed b.
Proof.
 unfold assembly_interval_normalize,value_clip.
 destruct (Z.max (interval_lower a) word_minimum <=? Z.min (interval_upper a) word_maximum) eqn:E;
 [|discriminate]. intro H; inversion H; subst b; apply Z.leb_le in E.
 unfold interval_well_formed; cbn; repeat split; auto; [apply Z.le_max_r|apply Z.le_min_r].
Qed.
