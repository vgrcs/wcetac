(* SPDX-License-Identifier: BSD-3-Clause
   Finite alternatives embed by existential union. The semantic meet
   completion is explicit and is not an executable finite-list lattice. *)
From Stdlib Require Import List.
From WcetProof Require Import SemanticHull.
Import ListNotations.
Section CollectingDomain.
Context {Abstract Concrete : Type}.
Variable universe : Concrete -> Prop.
Variable component_gamma : Abstract -> Concrete -> Prop.
Definition alternatives_gamma (rows : list Abstract) c := exists a, In a rows /\ component_gamma a c.
Definition alternatives_domain := semantic_domain universe alternatives_gamma.
Definition alternatives_alpha S := semantic_alpha universe alternatives_gamma S.
Definition alternatives_embed rows := semantic_embed universe alternatives_gamma rows.
Theorem alternatives_adjunction S a : (forall c, S c -> universe c) ->
 (semantic_le _ _ (alternatives_alpha S) a <-> forall c, S c -> semantic_gamma _ _ a c).
Proof. apply semantic_adjunction. Qed.
Theorem alternatives_representation rows c :
 semantic_gamma _ _ (alternatives_embed rows) c <-> universe c /\ exists a, In a rows /\ component_gamma a c.
Proof. reflexivity. Qed.
Theorem alternatives_empty : semantic_equiv _ _ (alternatives_alpha (fun _=>False)) (alternatives_embed []).
Proof. apply semantic_empty; intros c [a [H _]]; inversion H. Qed.
Theorem alternatives_append a b c : alternatives_gamma (a++b) c <->
 alternatives_gamma a c \/ alternatives_gamma b c.
Proof.
 unfold alternatives_gamma; split.
 - intros [r [Hr Hg]]; apply in_app_or in Hr; destruct Hr; [left|right]; exists r; auto.
 - intros [[r [Hr Hg]]|[r [Hr Hg]]]; exists r; split; auto; apply in_or_app; auto.
Qed.
Theorem alternatives_union_exact a b :
 semantic_equiv _ _ (alternatives_alpha (fun c =>
 semantic_gamma _ _ (alternatives_embed a) c \/ semantic_gamma _ _ (alternatives_embed b) c))
 (alternatives_embed (a++b)).
Proof.
 intro c; split.
 - intros [Hw H]; split; [exact Hw|apply H].
   intros d [[_ Ha]|[_ Hb]]; apply alternatives_append; auto.
 - intros [Hw H]; apply semantic_hull_contains.
   + intros d [[Hd _]|[Hd _]]; exact Hd.
   + apply alternatives_append in H; destruct H; [left|right]; split; auto.
Qed.
Theorem alternatives_coverage_sound rows upper :
 (forall a, In a rows -> exists b, In b upper /\ forall c, component_gamma a c -> component_gamma b c) ->
 semantic_le _ _ (alternatives_embed rows) (alternatives_embed upper).
Proof.
 intros H c [Hw [a [Ha Hg]]]; split; [exact Hw|].
 destruct (H a Ha) as [b [Hb Hcover]]; exists b; auto.
Qed.
Theorem alternatives_post_adapter (step : Concrete -> Concrete -> Prop) rows outputs :
 (forall c d, universe c -> step c d -> universe d) ->
 (forall a c d, In a rows -> component_gamma a c -> step c d ->
   exists b, In b outputs /\ component_gamma b d) ->
 semantic_le _ _ (alternatives_alpha (fun d=>exists c,
 semantic_gamma _ _ (alternatives_embed rows) c /\ step c d)) (alternatives_embed outputs).
Proof.
 intros Hworld Hstep; apply semantic_alpha_embed.
 - intros d [c [[Hw _] Hs]]; eauto.
 - intros d [c [[Hw [a [Ha Hg]]] Hs]]; eapply Hstep; eauto.
Qed.
End CollectingDomain.
