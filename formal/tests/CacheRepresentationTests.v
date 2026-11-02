(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Exact residency shapes and the deliberate distinction from abstract
   must-cache bounds. Tests do not require a particular reachable history. *)
From Stdlib Require Import List Arith Bool Lia.
From WcetProof Require Import CacheLRU CacheRepresentation.
Import ListNotations.

Definition crt_entries : list(nat*nat) := [(10,10);(20,20);(30,30)].
Definition crt_cache := cache_stack_lookup Nat.eq_dec crt_entries.
Definition crt_next address := cache_concrete_access Nat.eq_dec 3 (fun x:nat=>x) crt_cache address.

Example crt_arbitrary_finite_stack_admitted :
  cache_stack_admittedb Nat.eq_dec Nat.eq_dec 3 (fun x:nat=>x) crt_entries=true.
Proof. vm_compute; reflexivity. Qed.

Example crt_stack_has_exact_representation :
  cache_exact_representation 3 (fun x:nat=>x) crt_cache.
Proof. apply cache_stack_admission_sound with (value_eq_dec:=Nat.eq_dec); exact crt_arbitrary_finite_stack_admitted. Qed.

Example crt_duplicate_address_encoding_denied :
  cache_stack_admittedb Nat.eq_dec Nat.eq_dec 3 (fun x:nat=>x) [(10,10);(10,10)]=false.
Proof. vm_compute; reflexivity. Qed.

Example crt_wrong_immutable_value_denied :
  cache_stack_admittedb Nat.eq_dec Nat.eq_dec 3 (fun x:nat=>x) [(10,99)]=false.
Proof. vm_compute; reflexivity. Qed.

Example crt_excess_residents_denied :
  cache_stack_admittedb Nat.eq_dec Nat.eq_dec 2 (fun x:nat=>x) crt_entries=false.
Proof. vm_compute; reflexivity. Qed.

Example crt_hit_moves_only_younger_ages :
  crt_next 20 20=Some(0,20) /\ crt_next 20 10=Some(1,10) /\ crt_next 20 30=Some(2,30).
Proof. vm_compute; repeat split; reflexivity. Qed.

Example crt_miss_evicts_the_oldest :
  crt_next 40 40=Some(0,40) /\ crt_next 40 10=Some(1,10) /\
  crt_next 40 20=Some(2,20) /\ crt_next 40 30=None.
Proof. vm_compute; repeat split; reflexivity. Qed.

Example crt_hits_and_misses_preserve_exactness address :
  cache_exact_representation 3 (fun x:nat=>x) (crt_next address).
Proof. apply cache_exact_access_preserves; exact crt_stack_has_exact_representation. Qed.

Example crt_zero_capacity_retains_nothing address query :
  cache_concrete_access Nat.eq_dec 0 (fun x:nat=>x) (fun _=>None) address query=None.
Proof. unfold cache_concrete_access; destruct(Nat.eq_dec query address); reflexivity. Qed.

Definition crt_duplicate_age address :=
  if Nat.eq_dec address 10 then Some(0,10)
  else if Nat.eq_dec address 20 then Some(0,20) else None.

Example crt_legacy_age_value_check_allows_duplicate_age :
  cache_admitted 3 (fun x:nat=>x) crt_duplicate_age /\
  ~cache_exact_representation 3 (fun x:nat=>x) crt_duplicate_age.
Proof.
  split.
  - intros address age value; unfold crt_duplicate_age.
    destruct(Nat.eq_dec address 10), (Nat.eq_dec address 20);
      intros H; inversion H; subst; split; reflexivity || lia.
  - intros [_ [Hunique _]].
    assert (10=20) by (eapply Hunique; reflexivity). discriminate.
Qed.

Definition crt_gap address := if Nat.eq_dec address 10 then Some(1,10) else None.
Example crt_gap_is_not_exact_lru :
  ~cache_exact_representation 3 (fun x:nat=>x) crt_gap.
Proof.
  intros H. destruct(cache_exact_has_younger _ _ _ 10 1 10 0 H eq_refl ltac:(lia))
    as [address [value Hlookup]].
  unfold crt_gap in Hlookup; destruct(Nat.eq_dec address 10); discriminate.
Qed.

Example crt_must_bounds_need_not_be_exact :
  cache_contains
    (cache_must_access Nat.eq_dec 3 (fun x:nat=>x) crt_cache 10) (crt_next 10) /\
  cache_must_access Nat.eq_dec 3 (fun x:nat=>x) crt_cache 10 30=None /\
  crt_next 10 30=Some(2,30).
Proof.
  split; [apply cache_must_access_contains; apply cache_information_refl|].
  vm_compute; split; reflexivity.
Qed.

Example crt_any_resident_enumeration_is_capacity_bounded addresses :
  NoDup addresses -> Forall(fun address=>cache_hit (crt_next 20) address=true) addresses ->
  length addresses<=3.
Proof. apply (cache_exact_resident_bound 3 (fun x:nat=>x) (crt_next 20) addresses),crt_hits_and_misses_preserve_exactness. Qed.

Print Assumptions crt_hits_and_misses_preserve_exactness.
Print Assumptions crt_any_resident_enumeration_is_capacity_bounded.
