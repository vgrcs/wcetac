(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import LRCache CacheLRU.
Import ListNotations.

Definition test_instruction (address : nat) := 100 + address.
Definition test_buckets : list (list (nat * nat)) :=
  [[(0,100)]; [(1,101)]; [(2,102)]].
Definition test_old_cache := cache_bucket_lookup Nat.eq_dec test_buckets.
Definition test_must_access := cache_must_access Nat.eq_dec 3 test_instruction.
Definition test_concrete_access := cache_concrete_access Nat.eq_dec 3 test_instruction.

Example must_hit_preserved_for_accessed_word :
  cache_hit (test_must_access test_old_cache 0) 0 = true.
Proof. reflexivity. Qed.
Example concrete_lru_hit_keeps_older_resident :
  test_concrete_access test_old_cache 0 2 = Some (2,102).
Proof. reflexivity. Qed.
Example prototype_overaging_can_forget_older_resident :
  test_must_access test_old_cache 0 2 = None.
Proof. reflexivity. Qed.
Example conservative_hit_update_still_contains :
  cache_contains (test_must_access test_old_cache 0)
                 (test_concrete_access test_old_cache 0).
Proof. apply cache_must_access_contains, cache_information_refl. Qed.

Example joining_residency_uses_larger_age :
  cache_must_join Nat.eq_dec test_old_cache (test_must_access test_old_cache 0) 1 =
  Some (2,101).
Proof. reflexivity. Qed.
Example joining_requires_residency_on_both_paths :
  cache_must_join Nat.eq_dec test_old_cache (test_must_access test_old_cache 0) 2 = None.
Proof. reflexivity. Qed.
Example incompatible_instruction_values_are_forgotten :
  cache_must_join Nat.eq_dec (fun _ : nat => Some (0,100))
                             (fun _ : nat => Some (0,999)) 0 = None.
Proof. reflexivity. Qed.
Example zero_capacity_does_not_insert :
  cache_must_access Nat.eq_dec 0 test_instruction (fun _ => None) 0 0 = None.
Proof. reflexivity. Qed.
Example zero_capacity_sequence_remains_empty :
  cache_prototype_update Nat.eq_dec 0 test_instruction [] 0 = [].
Proof. reflexivity. Qed.
Example first_bucket_removal_really_shifts_empty_bucket :
  cache_prototype_update Nat.eq_dec 3 test_instruction test_buckets 0 =
  [[(0,100)]; []; [(1,101)]].
Proof. reflexivity. Qed.
Example test_buckets_unique : cache_bucket_unique Nat.eq_dec test_buckets.
Proof.
  apply cache_unique_addresses_imply_bucket_unique. simpl.
  repeat constructor; simpl; intuition discriminate.
Qed.
Example actual_bucket_update_matches_age_map address :
  cache_bucket_lookup Nat.eq_dec
    (cache_prototype_update Nat.eq_dec 3 test_instruction test_buckets 0) address =
  test_must_access test_old_cache 0 address.
Proof.
  apply cache_prototype_update_interpretation; [reflexivity|exact test_buckets_unique].
Qed.

Definition test_events : list (@lr_cache_event nat (@age_cache nat nat)) :=
  [lr_cache_access 0; lr_cache_access 2].
Example concrete_two_hits :
  lr_concrete_misses cache_hit test_concrete_access test_old_cache test_events = 0.
Proof. reflexivity. Qed.
Example must_cache_counts_conservative_miss :
  lr_abstract_misses cache_hit test_must_access (cache_must_join Nat.eq_dec)
    test_old_cache test_events = 1.
Proof. reflexivity. Qed.
Example checked_cache_history_dominates :
  lr_concrete_misses cache_hit test_concrete_access test_old_cache test_events <=
  lr_abstract_misses cache_hit test_must_access (cache_must_join Nat.eq_dec)
    test_old_cache test_events.
Proof.
  apply (proj2 (cache_coordinated_history Nat.eq_dec Nat.eq_dec 3 test_instruction
    test_events test_old_cache test_old_cache (cache_information_refl test_old_cache))).
Qed.

Print Assumptions conservative_hit_update_still_contains.
Print Assumptions actual_bucket_update_matches_age_map.
Print Assumptions checked_cache_history_dominates.
