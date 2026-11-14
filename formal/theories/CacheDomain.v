(* SPDX-License-Identifier: BSD-3-Clause
   Must-cache semantic adjunction over independently well-formed exact LRU
   caches. The completion is explicit; raw age maps are not asserted complete
   or canonical. No service, scheduler or producer premise is involved. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import SemanticHull CacheLRU CacheRepresentation.
Import ListNotations.
Section CacheDomain.
Context {Address Value : Type}.
Variable address_eq_dec : forall x y : Address, {x=y}+{x<>y}.
Variable value_eq_dec : forall x y : Value, {x=y}+{x<>y}.
Variable capacity : nat.
Variable instruction : Address -> Value.
Definition cache_domain_universe := @cache_exact_representation Address Value capacity instruction.
Definition cache_domain_meaning (a : option (@age_cache Address Value)) c :=
 match a with None => False | Some facts => cache_contains facts c end.
Definition cache_domain := semantic_domain cache_domain_universe cache_domain_meaning.
Definition cache_domain_alpha S := semantic_alpha cache_domain_universe cache_domain_meaning S.
Definition cache_domain_gamma (a : cache_domain) := semantic_gamma _ _ a.
Definition cache_domain_le (a b : cache_domain) := semantic_le _ _ a b.
Definition cache_domain_embed a := semantic_embed cache_domain_universe cache_domain_meaning a.
Theorem cache_domain_adjunction S a : (forall c, S c -> cache_domain_universe c) ->
 (cache_domain_le (cache_domain_alpha S) a <-> forall c, S c -> cache_domain_gamma a c).
Proof. apply semantic_adjunction. Qed.
Theorem cache_domain_representation a c :
 cache_domain_gamma (cache_domain_embed (Some a)) c <->
 cache_domain_universe c /\ cache_contains a c.
Proof. reflexivity. Qed.
Theorem cache_domain_bottom :
 semantic_equiv _ _ (cache_domain_alpha (fun _=>False)) (cache_domain_embed None).
Proof. apply semantic_empty; cbn; auto. Qed.
Theorem cache_domain_empty_facts_top c :
 cache_domain_gamma (cache_domain_embed (Some (@cache_empty Address Value))) c <-> cache_domain_universe c.
Proof. split; [intros [H _]; exact H|intro H; split; [exact H|apply cache_empty_contains]]. Qed.
Theorem cache_domain_empty_facts_not_bottom :
 ~ cache_domain_le (cache_domain_embed (Some (@cache_empty Address Value))) (cache_domain_embed None).
Proof.
 intro H; specialize (H (@cache_empty Address Value)).
 assert (Hg : cache_domain_gamma (cache_domain_embed (Some (@cache_empty Address Value))) (@cache_empty Address Value)).
 { split; [apply cache_exact_empty|apply cache_empty_contains]. }
 exact (proj2 (H Hg)).
Qed.
Theorem cache_domain_information_sound a b : cache_information_le a b ->
 cache_domain_le (cache_domain_embed (Some a)) (cache_domain_embed (Some b)).
Proof.
 intros H c [Hw Hc]; split; [exact Hw|].
 exact (cache_information_trans c a b Hc H).
Qed.
Theorem cache_domain_join_sound a b :
 cache_domain_le (cache_domain_alpha (fun c =>
 cache_domain_gamma (cache_domain_embed (Some a)) c \/ cache_domain_gamma (cache_domain_embed (Some b)) c))
 (cache_domain_embed (Some (cache_must_join value_eq_dec a b))).
Proof.
 apply cache_domain_adjunction.
 - intros c [[Hw _]|[Hw _]]; exact Hw.
 - intros c [[Hw Hc]|[Hw Hc]]; split; try exact Hw.
   + now apply cache_join_contains_left.
   + now apply cache_join_contains_right.
Qed.
Definition cache_domain_post a accessed c := exists before,
 cache_domain_gamma (cache_domain_embed (Some a)) before /\
 c=cache_concrete_access address_eq_dec capacity instruction before accessed.
Theorem cache_domain_post_bounded a accessed :
 forall c, cache_domain_post a accessed c -> cache_domain_universe c.
Proof. intros c [before [[Hw _] ->]]; now apply cache_exact_access_preserves. Qed.
Theorem cache_domain_access_sound a accessed :
 cache_domain_le (cache_domain_alpha (cache_domain_post a accessed))
 (cache_domain_embed (Some (cache_must_access address_eq_dec capacity instruction a accessed))).
Proof.
 apply cache_domain_adjunction; [apply cache_domain_post_bounded|].
 intros c [before [[Hw Hc] ->]]; split.
 - now apply cache_exact_access_preserves.
 - now apply cache_must_access_contains.
Qed.
(* The abstract update deliberately overages some hits: only containment,
   not equality with the best semantic transformer, is established here. *)
End CacheDomain.
