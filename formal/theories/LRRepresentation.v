(* SPDX-License-Identifier: BSD-3-Clause
   The representation construction is independent of the LR service theorem.
   Sets below are predicates: no finite-set completeness claim is made. *)
From Stdlib Require Import Relations.

Section Representation.
  Context {Concrete Abstract : Type}.
  Variable leA : Abstract -> Abstract -> Prop.
  Hypothesis leA_refl : forall a, leA a a.
  Hypothesis leA_trans : forall a b c, leA a b -> leA b c -> leA a c.
  Variable join : (Abstract -> Prop) -> Abstract.
  Hypothesis join_upper : forall S a, S a -> leA a (join S).
  Hypothesis join_least : forall S a,
      (forall b, S b -> leA b a) -> leA (join S) a.
  Variable representation : Concrete -> Abstract.

  Definition abstraction (X : Concrete -> Prop) : Abstract :=
    join (fun a => exists x, X x /\ a = representation x).

  Definition concretization (a : Abstract) (x : Concrete) : Prop :=
    leA (representation x) a.

  Theorem representation_adjunction X a :
    leA (abstraction X) a <->
    (forall x, X x -> concretization a x).
  Proof.
    split.
    - intros H x Hx. unfold concretization.
      eapply leA_trans; [| exact H].
      apply join_upper. exists x. auto.
    - intros H. apply join_least. intros b [x [Hx ->]]. apply H, Hx.
  Qed.

  Theorem abstraction_sound X :
    forall x, X x -> concretization (abstraction X) x.
  Proof. apply representation_adjunction. apply leA_refl. Qed.

  Theorem abstraction_best X a :
    (forall x, X x -> concretization a x) -> leA (abstraction X) a.
  Proof. apply representation_adjunction. Qed.

  Theorem abstraction_monotone X Y :
    (forall x, X x -> Y x) -> leA (abstraction X) (abstraction Y).
  Proof.
    intros H. apply representation_adjunction. intros x Hx.
    apply abstraction_sound, H, Hx.
  Qed.

  Theorem concretization_monotone a b :
    leA a b -> forall x, concretization a x -> concretization b x.
  Proof. unfold concretization. intros H x Hx. eapply leA_trans; eauto. Qed.
End Representation.
