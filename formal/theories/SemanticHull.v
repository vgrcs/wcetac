(* SPDX-License-Identifier: BSD-3-Clause
   Constructive meet completion of a family of concretizations. This supplies
   a semantic adjunction, not a claim that finite encodings are complete. *)
From Stdlib Require Import List.
Import ListNotations.
Section Hull.
Context {Concrete Basis : Type}.
Variable universe : Concrete -> Prop.
Variable meaning : Basis -> Concrete -> Prop.
Definition semantic_hull (S : Concrete -> Prop) x := universe x /\
 forall b, (forall y, S y -> meaning b y) -> meaning b x.
Lemma semantic_hull_contains S : (forall x, S x -> universe x) ->
 forall x, S x -> semantic_hull S x.
Proof. intros Hw x Hx; split; [now apply Hw|intros b Hb; now apply Hb]. Qed.
Lemma semantic_hull_monotone S T : (forall x, S x -> T x) ->
 forall x, semantic_hull S x -> semantic_hull T x.
Proof. intros H x [Hw Hx]; split; [exact Hw|intros b Hb; apply Hx; auto]. Qed.
Lemma semantic_hull_idempotent S x : semantic_hull (semantic_hull S) x -> semantic_hull S x.
Proof. intros [Hw Hx]; split; [exact Hw|intros b Hb; apply Hx; intros y [_ Hy]; now apply Hy]. Qed.
Record semantic_domain := SemanticDomain {
 semantic_gamma : Concrete -> Prop;
 semantic_bounded : forall x, semantic_gamma x -> universe x;
 semantic_closed : forall x, semantic_hull semantic_gamma x -> semantic_gamma x
}.
Definition semantic_le a b := forall x, semantic_gamma a x -> semantic_gamma b x.
Definition semantic_equiv a b := forall x, semantic_gamma a x <-> semantic_gamma b x.
Definition semantic_alpha S : semantic_domain :=
 {| semantic_gamma:=semantic_hull S; semantic_bounded:=fun x H=>proj1 H;
 semantic_closed:=semantic_hull_idempotent S |}.
Theorem semantic_adjunction S a : (forall x, S x -> universe x) ->
 (semantic_le (semantic_alpha S) a <-> forall x, S x -> semantic_gamma a x).
Proof.
 intro Hw; split.
 - intros H x Hx; apply H; now apply semantic_hull_contains.
 - intros H x Hx; apply semantic_closed; eapply semantic_hull_monotone; eauto.
Qed.
Theorem semantic_alpha_sound S : (forall x, S x -> universe x) ->
 forall x, S x -> semantic_gamma (semantic_alpha S) x.
Proof. apply semantic_hull_contains. Qed.
Theorem semantic_alpha_best S a : (forall x, S x -> universe x) ->
 (forall x, S x -> semantic_gamma a x) -> semantic_le (semantic_alpha S) a.
Proof. intros H; apply (proj2 (semantic_adjunction S a H)). Qed.
Definition semantic_transform (f : (Concrete -> Prop) -> Concrete -> Prop) a :=
 semantic_alpha (f (semantic_gamma a)).
Theorem semantic_transform_best f a b : (forall x, f (semantic_gamma a) x -> universe x) ->
 (semantic_le (semantic_transform f a) b <-> forall x, f (semantic_gamma a) x -> semantic_gamma b x).
Proof. apply semantic_adjunction. Qed.
Definition semantic_embed (b : Basis) : semantic_domain.
Proof.
 refine {| semantic_gamma:=fun x=>universe x /\ meaning b x |}; [intros x H; exact (proj1 H)|].
 intros x [Hw Hx]; split; [exact Hw|apply Hx; intros y [_ Hy]; exact Hy].
Defined.
Theorem semantic_alpha_embed S b : (forall x, S x -> universe x) ->
 (semantic_le (semantic_alpha S) (semantic_embed b) <-> forall x, S x -> meaning b x).
Proof.
 intro Hw; rewrite semantic_adjunction by exact Hw.
 split; [intros H x Hx; exact (proj2 (H x Hx))|intros H x Hx; split; auto].
Qed.
Theorem semantic_insertion a : semantic_equiv (semantic_alpha (semantic_gamma a)) a.
Proof. intro x; split; [apply semantic_closed|apply semantic_hull_contains,semantic_bounded]. Qed.
Definition semantic_sup {I : Type} (f : I -> semantic_domain) :=
 semantic_alpha (fun x => exists i, semantic_gamma (f i) x).
Lemma semantic_sup_upper I (f : I -> semantic_domain) i : semantic_le (f i) (semantic_sup f).
Proof.
 intros x Hx; apply semantic_hull_contains; [intros y [j Hj]; exact (semantic_bounded (f j) y Hj)|exists i; exact Hx].
Qed.
Lemma semantic_sup_least I (f : I -> semantic_domain) a :
 (forall i, semantic_le (f i) a) -> semantic_le (semantic_sup f) a.
Proof.
 intro H; apply semantic_adjunction; [intros x [i Hi]; exact (semantic_bounded (f i) x Hi)|intros x [i Hi]; exact (H i x Hi)].
Qed.
Definition semantic_inf {I : Type} (f : I -> semantic_domain) : semantic_domain.
Proof.
 refine {| semantic_gamma:=fun x=>universe x /\ forall i, semantic_gamma (f i) x |}.
 - intros x H; exact (proj1 H).
 - intros x H; split; [exact (proj1 H)|intro i; apply semantic_closed].
   apply (semantic_hull_monotone (fun y=>universe y /\ forall j,semantic_gamma (f j) y)
     (semantic_gamma (f i))); [intros y [_ Hy]; apply Hy|exact H].
Defined.
Lemma semantic_inf_lower I (f : I -> semantic_domain) i : semantic_le (semantic_inf f) (f i).
Proof. intros x [_ H]; apply H. Qed.
Lemma semantic_inf_greatest I (f : I -> semantic_domain) a :
 (forall i, semantic_le a (f i)) -> semantic_le a (semantic_inf f).
Proof. intros H x Hx; split; [exact (semantic_bounded a x Hx)|intro i; exact (H i x Hx)]. Qed.
Lemma semantic_le_refl a : semantic_le a a.
Proof. intros x H; exact H. Qed.
Lemma semantic_le_trans a b c : semantic_le a b -> semantic_le b c -> semantic_le a c.
Proof. intros H K x Hx; apply K,H,Hx. Qed.
Lemma semantic_le_antisym a b : semantic_le a b -> semantic_le b a -> semantic_equiv a b.
Proof. intros H K x; split; auto. Qed.
Lemma semantic_empty bottom : (forall x, ~ meaning bottom x) ->
 semantic_equiv (semantic_alpha (fun _=>False)) (semantic_embed bottom).
Proof.
 intros Hb x; split.
 - intros [Hw Hx]; split; [exact Hw|apply Hx; intros y Hy; contradiction].
 - intros [_ H]; exfalso; exact (Hb x H).
Qed.
End Hull.
