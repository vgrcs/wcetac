(* SPDX-License-Identifier: BSD-3-Clause
   Constructive Moore-family presentation of signed Word32 intervals.
   Semantic alpha is an intersection of covering endpoint intervals; it is
   proof-level, not an executable enumeration of the Word32 universe.
   Domain equality is pointwise equivalence, with no extensionality axiom. *)
From Stdlib Require Import ZArith List Lia.
From WcetProof Require Import Word32.
Import ListNotations.
Open Scope Z_scope.
Definition word_set (S : Z -> Prop) := forall x, S x -> word_minimum<=x<=word_maximum.
Definition interval_hull (S : Z -> Prop) x :=
 word_minimum<=x<=word_maximum /\
 forall a, (forall y, S y -> interval_gamma a y) -> interval_gamma a x.
Lemma interval_hull_contains S : word_set S -> forall x, S x -> interval_hull S x.
Proof. intros Hw x Hx; split; [now apply Hw|intros a Ha; now apply Ha]. Qed.
Lemma interval_hull_monotone S T :
 (forall x, S x -> T x) -> forall x, interval_hull S x -> interval_hull T x.
Proof. intros H x [Hw Hx]; split; [exact Hw|intros a Ha; apply Hx; auto]. Qed.
Lemma interval_hull_closed S x : interval_hull (interval_hull S) x -> interval_hull S x.
Proof.
 intros [Hw Hx]; split; [exact Hw|intros a Ha; apply Hx; intros y [_ Hy]; now apply Hy].
Qed.
Record word_interval_domain := WordIntervalDomain {
 word_interval_member : Z -> Prop;
 word_interval_bounded : word_set word_interval_member;
 word_interval_closed : forall x, interval_hull word_interval_member x -> word_interval_member x
}.
Definition word_interval_le a b := forall x, word_interval_member a x -> word_interval_member b x.
Definition word_interval_equiv a b := forall x, word_interval_member a x <-> word_interval_member b x.
Definition word_interval_alpha S : word_interval_domain :=
 {| word_interval_member := interval_hull S;
    word_interval_bounded := fun x H => proj1 H;
    word_interval_closed := interval_hull_closed S |}.
Definition word_interval_gamma a := word_interval_member a.
Theorem word_interval_adjunction S a : word_set S ->
 (word_interval_le (word_interval_alpha S) a <->
  forall x, S x -> word_interval_gamma a x).
Proof.
 intro Hw; split.
 - intros H x Hx; apply H; now apply interval_hull_contains.
 - intros H x Hx; apply word_interval_closed.
   eapply interval_hull_monotone; [exact H|exact Hx].
Qed.
Theorem word_interval_alpha_sound S : word_set S ->
 forall x, S x -> word_interval_gamma (word_interval_alpha S) x.
Proof. apply interval_hull_contains. Qed.
Theorem word_interval_alpha_best S a : word_set S ->
 (forall x, S x -> word_interval_gamma a x) -> word_interval_le (word_interval_alpha S) a.
Proof. intros Hw; apply (proj2 (word_interval_adjunction S a Hw)). Qed.
Theorem word_interval_insertion a :
 word_interval_equiv (word_interval_alpha (word_interval_gamma a)) a.
Proof.
 intro x; split; [apply word_interval_closed|apply interval_hull_contains,word_interval_bounded].
Qed.
Definition word_interval_bottom : word_interval_domain.
Proof.
 refine {| word_interval_member := fun _ => False |}; [intros x H; contradiction|].
 intros x [_ H]; specialize (H (SignedInterval 1 0) ltac:(intros y Hy; contradiction)).
 unfold interval_gamma in H; cbn in H; lia.
Defined.
Definition word_interval_embed (a : signed_interval) : word_interval_domain.
Proof.
 refine {| word_interval_member := interval_gamma a |}.
 - intros x H; exact (proj1 H).
 - intros x [_ H]; apply H; auto.
Defined.
Definition word_interval_lift (a : option signed_interval) :=
 match a with None => word_interval_bottom | Some b => word_interval_embed b end.
Lemma word_interval_embed_gamma a x : word_interval_gamma (word_interval_embed a) x <-> interval_gamma a x.
Proof. reflexivity. Qed.
Theorem word_interval_empty : word_interval_equiv (word_interval_alpha (fun _ => False)) word_interval_bottom.
Proof.
 intro x; split; [intros H; apply (word_interval_closed word_interval_bottom x); exact H|contradiction].
Qed.
Theorem word_interval_embed_order a b : interval_well_formed a ->
 (word_interval_le (word_interval_embed a) (word_interval_embed b) <-> interval_included a b).
Proof.
 intro Ha; split; [|intros H x Hx; now apply (interval_inclusion_sound a b H)].
 intro H; change (forall x, interval_gamma a x -> interval_gamma b x) in H; assert (Hl : interval_gamma a (interval_lower a)) by (unfold interval_gamma,interval_well_formed in *; lia).
 assert (Hu : interval_gamma a (interval_upper a)) by (unfold interval_gamma,interval_well_formed in *; lia).
 specialize (H (interval_lower a)) as Hlo; specialize (H (interval_upper a)) as Hhi.
 apply Hlo in Hl; apply Hhi in Hu; unfold interval_gamma,interval_included in *; lia.
Qed.
(* Arbitrary joins/meets exist in the semantic presentation. *)
Definition word_interval_sup {I : Type} (family : I -> word_interval_domain) :=
 word_interval_alpha (fun x => exists i, word_interval_gamma (family i) x).
Lemma word_interval_sup_upper I (family : I -> word_interval_domain) i :
 word_interval_le (family i) (word_interval_sup family).
Proof.
 intros x Hx; apply interval_hull_contains.
 - intros y [j Hj]; exact (word_interval_bounded (family j) y Hj).
 - exists i; exact Hx.
Qed.
Lemma word_interval_sup_least I (family : I -> word_interval_domain) a :
 (forall i, word_interval_le (family i) a) -> word_interval_le (word_interval_sup family) a.
Proof.
 intro H; apply word_interval_alpha_best.
 - intros y [j Hj]; exact (word_interval_bounded (family j) y Hj).
 - intros y [j Hj]; exact (H j y Hj).
Qed.
Definition word_interval_inf {I : Type} (family : I -> word_interval_domain) : word_interval_domain.
Proof.
 refine {| word_interval_member := fun x => word_minimum<=x<=word_maximum /\
   forall i, word_interval_gamma (family i) x |}.
 - intros x H; exact (proj1 H).
 - intros x H; split; [exact (proj1 H)|intro i; apply word_interval_closed].
   apply (interval_hull_monotone (fun y => word_minimum<=y<=word_maximum /\ forall j, word_interval_gamma (family j) y)
    (word_interval_gamma (family i))); [intros y [_ Hy]; apply Hy|exact H].
Defined.
Lemma word_interval_inf_lower I (family : I -> word_interval_domain) i :
 word_interval_le (word_interval_inf family) (family i).
Proof. intros x [_ H]; apply H. Qed.
Lemma word_interval_inf_greatest I (family : I -> word_interval_domain) a :
 (forall i, word_interval_le a (family i)) -> word_interval_le a (word_interval_inf family).
Proof. intros H x Hx; split; [exact (word_interval_bounded a x Hx)|intro i; exact (H i x Hx)]. Qed.
Theorem word_interval_join_adapter a b : interval_well_formed a -> interval_well_formed b ->
 word_interval_equiv
 (word_interval_alpha (fun x => interval_gamma a x \/ interval_gamma b x))
 (word_interval_embed (interval_join a b)).
Proof.
 intros Ha Hb x; split.
 - intros [_ H]; apply H; intros y [Hy|Hy]; [now apply interval_join_left|now apply interval_join_right].
 - intro Hx; split; [exact (proj1 Hx)|intros c Hc].
   assert (Hac : interval_included a c).
   { apply (proj1 (word_interval_embed_order a c Ha)); intros y Hy; apply Hc; now left. }
   assert (Hbc : interval_included b c).
   { apply (proj1 (word_interval_embed_order b c Hb)); intros y Hy; apply Hc; now right. }
   exact (interval_inclusion_sound (interval_join a b) c (interval_join_least a b c Hac Hbc) x Hx).
Qed.
Lemma word_interval_le_refl a : word_interval_le a a.
Proof. intros x H; exact H. Qed.
Lemma word_interval_le_trans a b c : word_interval_le a b -> word_interval_le b c -> word_interval_le a c.
Proof. intros H K x Hx; apply K,H,Hx. Qed.
Lemma word_interval_le_antisym a b : word_interval_le a b -> word_interval_le b a -> word_interval_equiv a b.
Proof. intros H K x; split; auto. Qed.
Lemma word_interval_alpha_ext S T : (forall x, S x <-> T x) ->
 word_interval_equiv (word_interval_alpha S) (word_interval_alpha T).
Proof. intros H x; split; apply interval_hull_monotone; intros y Hy; apply H; exact Hy. Qed.
Definition word_interval_transform (f : (Z -> Prop) -> Z -> Prop) a :=
 word_interval_alpha (f (word_interval_gamma a)).
Theorem word_interval_transform_best f a b : word_set (f (word_interval_gamma a)) ->
 (word_interval_le (word_interval_transform f a) b <->
 forall x, f (word_interval_gamma a) x -> word_interval_gamma b x).
Proof. apply word_interval_adjunction. Qed.

(* Executable endpoint hull for finitely supplied values, never an enumeration
   of all Word32 values. Its admission hypothesis states the concrete universe. *)
Fixpoint word_interval_finite_hull (xs : list Z) : option signed_interval :=
 match xs with [] => None | x::rest =>
 match word_interval_finite_hull rest with
 | None => Some (SignedInterval x x)
 | Some a => Some (interval_join (SignedInterval x x) a) end end.
Lemma word_interval_singleton_wf x : word_minimum<=x<=word_maximum ->
 interval_well_formed (SignedInterval x x).
Proof. unfold interval_well_formed; cbn; lia. Qed.
Lemma word_interval_join_wf a b : interval_well_formed a -> interval_well_formed b ->
 interval_well_formed (interval_join a b).
Proof.
 unfold interval_well_formed,interval_join; cbn; intros Ha Hb.
 pose proof (Z.le_min_l (interval_lower a) (interval_lower b)).
 pose proof (Z.le_max_l (interval_upper a) (interval_upper b)).
 repeat split; [apply Z.min_glb; lia|lia|apply Z.max_lub; lia].
Qed.
Lemma word_interval_finite_wf xs a : word_set (fun x => In x xs) ->
 word_interval_finite_hull xs=Some a -> interval_well_formed a.
Proof.
 revert a; induction xs as [|x rest IH]; intros a Hw; cbn; [discriminate|].
 destruct (word_interval_finite_hull rest) as [b|] eqn:E; intro H; inversion H; subst a.
 - apply word_interval_join_wf; [apply word_interval_singleton_wf; apply Hw; now left|apply IH; [intros y Hy; apply Hw; now right|reflexivity]].
 - apply word_interval_singleton_wf; apply Hw; now left.
Qed.
Lemma word_interval_finite_none xs : word_interval_finite_hull xs=None -> xs=[].
Proof. destruct xs; cbn; [auto|destruct (word_interval_finite_hull xs); discriminate]. Qed.
Theorem word_interval_finite_adjunction xs : word_set (fun x => In x xs) ->
 word_interval_equiv (word_interval_alpha (fun x => In x xs))
   (word_interval_lift (word_interval_finite_hull xs)).
Proof.
 induction xs as [|x rest IH]; intro Hw.
 - apply word_interval_empty.
 - assert (Hx : word_minimum<=x<=word_maximum) by (apply Hw; now left).
   assert (Hr : word_set (fun y => In y rest)) by (intros y Hy; apply Hw; now right).
   specialize (IH Hr). cbn [word_interval_finite_hull].
   destruct (word_interval_finite_hull rest) as [a|] eqn:E.
   + intro y; split.
     * intros [_ Hy]; apply Hy; intros z [Hz|Hz].
       -- subst z; apply interval_join_left; unfold interval_gamma; cbn; lia.
       -- apply interval_join_right; apply (proj1 (IH z)); now apply interval_hull_contains.
     * intro Hy; split; [exact (proj1 Hy)|intros b Hb].
       assert (Hxb : interval_included (SignedInterval x x) b).
       { unfold interval_included; cbn; specialize (Hb x (or_introl eq_refl)); unfold interval_gamma in Hb; lia. }
       assert (Hab : interval_included a b).
       { apply (proj1 (word_interval_embed_order a b (word_interval_finite_wf rest a Hr E))).
         intros z Hz; apply (proj2 (IH z)) in Hz; destruct Hz as [_ Hz].
         apply Hz; intros v Hv; apply Hb; now right. }
       exact (interval_inclusion_sound _ _ (interval_join_least _ _ _ Hxb Hab) y Hy).
   + apply word_interval_finite_none in E; subst rest.
     intro y; split.
     * intros [_ Hy]; apply Hy; intros z [<-|[]]; unfold interval_gamma; cbn; lia.
     * intros [Hy Hxy]; split; [exact Hy|intros b Hb; cbn in Hxy; assert (y=x) by lia; subst; apply Hb; now left].
Qed.
Definition word_interval_endpoint_wf a := match a with
 | None => True | Some b => interval_well_formed b end.
Theorem word_interval_endpoint_unique a b :
 word_interval_endpoint_wf a -> word_interval_endpoint_wf b ->
 word_interval_equiv (word_interval_lift a) (word_interval_lift b) -> a=b.
Proof.
 destruct a as [a|],b as [b|]; cbn [word_interval_endpoint_wf]; intros Ha Hb He.
 - assert (Hab : interval_included a b).
   { apply (proj1 (word_interval_embed_order a b Ha)); intros x Hx; apply He,Hx. }
   assert (Hba : interval_included b a).
   { apply (proj1 (word_interval_embed_order b a Hb)); intros x Hx; apply He,Hx. }
   destruct a as [al ah],b as [bl bh]; unfold interval_included in *; cbn in *.
   assert (al=bl) by lia; assert (ah=bh) by lia; subst; reflexivity.
 - exfalso; apply (proj1 (He (interval_lower a))).
   change (interval_gamma a (interval_lower a)); unfold interval_gamma,interval_well_formed in *; lia.
 - exfalso; apply (proj2 (He (interval_lower b))).
   change (interval_gamma b (interval_lower b)); unfold interval_gamma,interval_well_formed in *; lia.
 - reflexivity.
Qed.
