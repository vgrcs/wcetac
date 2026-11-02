(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Preserve every possible cache classification as a separate successor.
   true denotes a hit; absence from a must cache is not a definite miss.
   Both successors use the existing sound must-cache update.  This can retain
   impossible alternatives, but requires neither a may domain nor a claim
   that a miss-timed execution dominates a hit-timed execution. *)
From Stdlib Require Import List Bool.
From WcetProof Require Import CacheLRU.
Import ListNotations.

Section CollectingCache.
Context {Address Value : Type}.
Variable address_eq_dec : forall x y : Address, {x = y} + {x <> y}.
Variable capacity : nat.
Variable instruction : Address -> Value.

Definition collecting_cache_outcomes (abstract : @age_cache Address Value)
    (address : Address) : list bool :=
  if cache_hit abstract address then [true] else [true; false].

Theorem collecting_cache_outcomes_contains abstract concrete address :
  cache_contains abstract concrete ->
  In (cache_hit concrete address) (collecting_cache_outcomes abstract address).
Proof.
  intros Hcontains. unfold collecting_cache_outcomes.
  destruct (cache_hit abstract address) eqn:Hhit.
  - rewrite (cache_must_hit_sound abstract concrete address Hcontains Hhit).
    simpl; auto.
  - destruct (cache_hit concrete address); simpl; auto.
Qed.

Theorem collecting_cache_guaranteed_hit abstract address :
  cache_hit abstract address = true ->
  collecting_cache_outcomes abstract address = [true].
Proof. intros H; unfold collecting_cache_outcomes; rewrite H; reflexivity. Qed.

Theorem collecting_cache_unknown_cases abstract address :
  cache_hit abstract address = false ->
  collecting_cache_outcomes abstract address = [true; false].
Proof. intros H; unfold collecting_cache_outcomes; rewrite H; reflexivity. Qed.

Theorem collecting_cache_outcomes_nodup abstract address :
  NoDup (collecting_cache_outcomes abstract address).
Proof.
  unfold collecting_cache_outcomes; destruct (cache_hit abstract address);
    repeat constructor; simpl; intuition discriminate.
Qed.

(* Losing residency information only introduces possible classifications. *)
Theorem collecting_cache_outcomes_monotone precise coarse address outcome :
  cache_information_le precise coarse ->
  In outcome (collecting_cache_outcomes precise address) ->
  In outcome (collecting_cache_outcomes coarse address).
Proof.
  intros Hle Hout. unfold collecting_cache_outcomes in *.
  destruct (cache_hit coarse address) eqn:Hcoarse.
  - rewrite (cache_must_hit_sound coarse precise address Hle Hcoarse) in Hout.
    exact Hout.
  - destruct outcome; simpl; auto.
Qed.

Definition collecting_cache_access (abstract : @age_cache Address Value)
    (address : Address) : list (bool * @age_cache Address Value) :=
  map (fun outcome =>
    (outcome, cache_must_access address_eq_dec capacity instruction abstract address))
    (collecting_cache_outcomes abstract address).

(* The output matching the actual outcome also covers the exact LRU update.
   The quantification includes arbitrary represented input states; no
   producer origin, reachability or least-invariant premise is used. *)
Theorem collecting_cache_access_contains abstract concrete address :
  cache_contains abstract concrete ->
  exists next,
    In (cache_hit concrete address, next) (collecting_cache_access abstract address) /\
    cache_contains next
      (cache_concrete_access address_eq_dec capacity instruction concrete address).
Proof.
  intros Hcontains.
  exists (cache_must_access address_eq_dec capacity instruction abstract address).
  split.
  - unfold collecting_cache_access. apply in_map_iff.
    exists (cache_hit concrete address). split; [reflexivity|].
    apply collecting_cache_outcomes_contains; exact Hcontains.
  - apply cache_must_access_contains; exact Hcontains.
Qed.

Theorem collecting_cache_access_admitted abstract address outcome next :
  cache_admitted capacity instruction abstract ->
  In (outcome, next) (collecting_cache_access abstract address) ->
  cache_admitted capacity instruction next.
Proof.
  intros Hadmit Hin. unfold collecting_cache_access in Hin.
  apply in_map_iff in Hin as [classified [Heq _]].
  inversion Heq; subst. apply cache_must_access_admitted; exact Hadmit.
Qed.

Theorem collecting_cache_access_outcomes abstract address :
  map fst (collecting_cache_access abstract address) =
  collecting_cache_outcomes abstract address.
Proof.
  unfold collecting_cache_access, collecting_cache_outcomes.
  destruct (cache_hit abstract address); reflexivity.
Qed.

End CollectingCache.

Print Assumptions collecting_cache_outcomes_contains.
Print Assumptions collecting_cache_outcomes_monotone.
Print Assumptions collecting_cache_access_contains.
Print Assumptions collecting_cache_access_admitted.
