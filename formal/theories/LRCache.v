(* SPDX-License-Identifier: BSD-3-Clause
   Coordinated must-cache theorem over a common access/retirement history.
   Transformer containment and retirement-join extensivity are explicit
   hypotheses. This module does not claim to prove the Haskell cache's
   implementation correspondence or the pipeline's common-prefix property. *)
From Stdlib Require Import List Arith Lia Bool.
Import ListNotations.

Section CoordinatedCache.
  Context {Address Concrete Abstract : Type}.
  Variable contains : Abstract -> Concrete -> Prop.
  Variable concreteHit : Concrete -> Address -> bool.
  Variable mustHit : Abstract -> Address -> bool.
  Variable concreteAccess : Concrete -> Address -> Concrete.
  Variable abstractAccess : Abstract -> Address -> Abstract.
  Variable abstractJoin : Abstract -> Abstract -> Abstract.

  Hypothesis must_hit_sound : forall a c address,
    contains a c -> mustHit a address = true -> concreteHit c address = true.
  Hypothesis access_contains : forall a c address,
    contains a c -> contains (abstractAccess a address) (concreteAccess c address).
  Hypothesis join_contains : forall a c extra,
    contains a c -> contains (abstractJoin a extra) c.

  (* Retirement events record precisely the extra cache operand being joined.
     The concrete event retains the effects of every access already issued. *)
  Inductive lr_cache_event :=
  | lr_cache_access : Address -> lr_cache_event
  | lr_cache_retire : Abstract -> lr_cache_event.

  Fixpoint lr_concrete_final c events :=
    match events with
    | [] => c
    | lr_cache_access address :: rest =>
        lr_concrete_final (concreteAccess c address) rest
    | lr_cache_retire _ :: rest => lr_concrete_final c rest
    end.

  Fixpoint lr_abstract_final a events :=
    match events with
    | [] => a
    | lr_cache_access address :: rest =>
        lr_abstract_final (abstractAccess a address) rest
    | lr_cache_retire extra :: rest =>
        lr_abstract_final (abstractJoin a extra) rest
    end.

  Definition lr_miss (hit : bool) : nat := if hit then 0 else 1.

  Fixpoint lr_concrete_misses c events : nat :=
    match events with
    | [] => 0
    | lr_cache_access address :: rest =>
        lr_miss (concreteHit c address) +
        lr_concrete_misses (concreteAccess c address) rest
    | lr_cache_retire _ :: rest => lr_concrete_misses c rest
    end.

  Fixpoint lr_abstract_misses a events : nat :=
    match events with
    | [] => 0
    | lr_cache_access address :: rest =>
        lr_miss (mustHit a address) +
        lr_abstract_misses (abstractAccess a address) rest
    | lr_cache_retire extra :: rest =>
        lr_abstract_misses (abstractJoin a extra) rest
    end.

  Theorem lr_must_miss_dominates a c address :
    contains a c -> lr_miss (concreteHit c address) <= lr_miss (mustHit a address).
  Proof.
    intros H. destruct (mustHit a address) eqn:Hhit.
    - rewrite (must_hit_sound _ _ _ H Hhit). simpl. lia.
    - destruct (concreteHit c address); simpl; lia.
  Qed.

  Theorem lr_coordinated_cache_history events a c :
    contains a c ->
    contains (lr_abstract_final a events) (lr_concrete_final c events) /\
    lr_concrete_misses c events <= lr_abstract_misses a events.
  Proof.
    revert a c. induction events as [|event rest IH]; intros a c Hcontains.
    - simpl. split; [assumption|lia].
    - destruct event as [address|extra]; simpl.
      + specialize (IH _ _ (access_contains a c address Hcontains)).
        pose proof (lr_must_miss_dominates a c address Hcontains).
        destruct IH. split; [assumption|lia].
      + apply IH, join_contains, Hcontains.
  Qed.
End CoordinatedCache.
