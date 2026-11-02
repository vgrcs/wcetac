(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import CacheLRU CollectingCache.
Import ListNotations.

Definition collecting_test_instruction (address : nat) := 100 + address.
Definition collecting_test_must : @age_cache nat nat :=
  fun address => if Nat.eq_dec address 20 then Some (1, 120) else None.
Definition collecting_test_hit_cache : @age_cache nat nat :=
  fun address => if Nat.eq_dec address 10 then Some (0, 110)
                else collecting_test_must address.
Definition collecting_test_miss_cache : @age_cache nat nat :=
  fun address => if Nat.eq_dec address 30 then Some (0, 130)
                else collecting_test_must address.

Example collecting_warm_hit_is_represented :
  cache_contains collecting_test_must collecting_test_hit_cache.
Proof.
  intros address age value H.
  unfold collecting_test_must in H.
  destruct (Nat.eq_dec address 20) as [->|Hneq]; [|discriminate].
  inversion H; subst. exists 1; split; [reflexivity|lia].
Qed.
Example collecting_actual_miss_is_represented :
  cache_contains collecting_test_must collecting_test_miss_cache.
Proof.
  intros address age value H.
  unfold collecting_test_must in H.
  destruct (Nat.eq_dec address 20) as [->|Hneq]; [|discriminate].
  inversion H; subst. exists 1; split; [reflexivity|lia].
Qed.
Example collecting_same_unknown_cache_has_both_cases :
  collecting_cache_outcomes collecting_test_must 10 = [true; false] /\
  cache_hit collecting_test_hit_cache 10 = true /\
  cache_hit collecting_test_miss_cache 10 = false.
Proof. repeat split; reflexivity. Qed.
Example collecting_warm_hit_successor_covered :
  exists next,
    In (true, next)
      (collecting_cache_access Nat.eq_dec 2 collecting_test_instruction
        collecting_test_must 10) /\
    cache_contains next
      (cache_concrete_access Nat.eq_dec 2 collecting_test_instruction
        collecting_test_hit_cache 10).
Proof.
  apply (collecting_cache_access_contains Nat.eq_dec 2 collecting_test_instruction
    collecting_test_must collecting_test_hit_cache 10).
  exact collecting_warm_hit_is_represented.
Qed.
Example collecting_miss_successor_covered :
  exists next,
    In (false, next)
      (collecting_cache_access Nat.eq_dec 2 collecting_test_instruction
        collecting_test_must 10) /\
    cache_contains next
      (cache_concrete_access Nat.eq_dec 2 collecting_test_instruction
        collecting_test_miss_cache 10).
Proof.
  apply (collecting_cache_access_contains Nat.eq_dec 2 collecting_test_instruction
    collecting_test_must collecting_test_miss_cache 10).
  exact collecting_actual_miss_is_represented.
Qed.
Example collecting_guaranteed_hit_excludes_miss :
  ~ In false (collecting_cache_outcomes collecting_test_must 20).
Proof. simpl; intuition discriminate. Qed.
Example collecting_unknown_postcache_forgets_old_entry :
  cache_must_access Nat.eq_dec 2 collecting_test_instruction
    collecting_test_must 10 20 = None.
Proof. reflexivity. Qed.
Example collecting_zero_capacity_can_retain_spurious_hit :
  collecting_cache_outcomes (@cache_empty nat nat) 10 = [true; false].
Proof. reflexivity. Qed.
Example collecting_zero_capacity_actual_miss_is_covered :
  exists next,
    In (false, next)
      (collecting_cache_access Nat.eq_dec 0 collecting_test_instruction
        cache_empty 10) /\
    cache_contains next
      (cache_concrete_access Nat.eq_dec 0 collecting_test_instruction
        cache_empty 10).
Proof.
  apply (collecting_cache_access_contains Nat.eq_dec 0 collecting_test_instruction
    cache_empty cache_empty 10), cache_empty_contains.
Qed.
Example collecting_zero_capacity_does_not_make_residency :
  forall address,
  cache_must_access Nat.eq_dec 0 collecting_test_instruction
    cache_empty 10 address = None.
Proof.
  intros address. unfold cache_must_access, cache_keep.
  destruct (Nat.eq_dec address 10); reflexivity.
Qed.

Print Assumptions collecting_warm_hit_successor_covered.
Print Assumptions collecting_miss_successor_covered.
Print Assumptions collecting_zero_capacity_actual_miss_is_covered.
