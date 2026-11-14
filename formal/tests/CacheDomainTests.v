(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List Arith Lia ZArith.
From WcetProof Require Import CacheLRU CacheRepresentation CacheDomain
 CollectingCache CollectingCacheFinite.
Import ListNotations.
Definition review_cache_bad : @age_cache nat nat :=
 fun address => if address <? 2 then Some (0,address) else None.
Example cache_domain_bad_map_admitted : cache_admitted 1 (fun x:nat=>x) review_cache_bad.
Proof.
 intros address age value H; unfold review_cache_bad in H.
 destruct (address <? 2); [inversion H; subst; auto|discriminate].
Qed.
Example cache_domain_bad_map_unrealizable c :
 cache_exact_representation 1 (fun x:nat=>x) c -> ~ cache_contains review_cache_bad c.
Proof.
 intros [_ [Hu _]] Hc.
 destruct (Hc 0 0 0 eq_refl) as [a [Ha Hla]].
 destruct (Hc 1 0 1 eq_refl) as [b [Hb Hlb]].
 assert (a=0) by lia; assert (b=0) by lia; subst a b.
 pose proof (Hu 0 1 0 0 1 Ha Hb); discriminate.
Qed.
Example cache_domain_repeated_age_facts_admitted :
 collecting_finite_cache_admitb 1 [(0%Z,0);(1%Z,0)]=true.
Proof. reflexivity. Qed.
Example cache_domain_unknown_retains_both :
 collecting_cache_outcomes (@cache_empty nat nat) 0=[true;false].
Proof. reflexivity. Qed.
Example cache_domain_known_retains_hit :
 collecting_cache_outcomes review_cache_bad 0=[true].
Proof. reflexivity. Qed.
Example cache_domain_empty_is_not_unreachable :
 cache_domain_gamma 1 (fun x:nat=>x) (cache_domain_embed 1 (fun x:nat=>x) (Some cache_empty)) cache_empty.
Proof. split; [apply cache_exact_empty|apply cache_empty_contains]. Qed.
Definition review_cache_two : @age_cache nat nat := fun address =>
 if Nat.eq_dec address 0 then Some (0,0) else
 if Nat.eq_dec address 1 then Some (1,1) else None.
Example cache_domain_conservative_hit_overaging :
 cache_hit (cache_concrete_access Nat.eq_dec 2 (fun x:nat=>x) review_cache_two 0) 1=true /\
 cache_hit (cache_must_access Nat.eq_dec 2 (fun x:nat=>x) review_cache_two 0) 1=false.
Proof. split; reflexivity. Qed.
