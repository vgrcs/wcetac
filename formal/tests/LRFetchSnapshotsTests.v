(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Natural-number cache tokens make the saved POST-access operands visible.
   These tests exercise snapshot expansion, not a new cache abstraction. *)
From Stdlib Require Import List Arith.
From WcetProof Require Import LRFetchSemantics LRFetchAlignment LRFetchSnapshots.
Import ListNotations.
Definition snapshot_test_access (cache address : nat) := cache + S address.
Definition snapshot_test_join := Nat.max.
Definition snapshot_test_hit (cache address : nat) := Nat.leb address cache.
Definition snapshot_test_start : @lr_snapshot_state nat nat := lr_snapshot_empty 0.
Definition snapshot_test_final : @lr_snapshot_state nat nat :=
  {| lr_snapshot_cache := 3;
     lr_snapshot_saved :=
       lr_snapshot_write Nat.eq_dec
         (lr_snapshot_write Nat.eq_dec
           (lr_snapshot_write Nat.eq_dec
             (lr_snapshot_write Nat.eq_dec (fun _ => None) 7 (Some 1)) 8 (Some 3)) 7 None) 8 None |}.
Definition snapshot_actual : list (@lr_snapshot_event nat nat) :=
  [LRSnapshotIssue 7 0;LRSnapshotIdle;LRSnapshotIssue 8 1;
   LRSnapshotRetire 7;LRSnapshotControl 8].
Definition snapshot_calculated : list (@lr_snapshot_event nat nat) :=
  [LRSnapshotIdle;LRSnapshotIssue 7 0;LRSnapshotIssue 8 1;
   LRSnapshotIdle;LRSnapshotRetire 7;LRSnapshotIdle;LRSnapshotControl 8;LRSnapshotIdle].
Definition snapshot_actual_output : list (@lr_fetch_event nat nat) :=
  [LRFetch 0;LRFetchIdle;LRFetch 1;LRFetchRetire 1;LRFetchControl 3].
Definition snapshot_calculated_output : list (@lr_fetch_event nat nat) :=
  [LRFetchIdle;LRFetch 0;LRFetch 1;LRFetchIdle;LRFetchRetire 1;
   LRFetchIdle;LRFetchControl 3;LRFetchIdle].

Example snapshot_actual_expands :
  lr_snapshot_expand Nat.eq_dec snapshot_test_access snapshot_test_join
    snapshot_actual snapshot_test_start = Some (snapshot_actual_output,snapshot_test_final).
Proof. reflexivity. Qed.
Example snapshot_calculated_expands :
  lr_snapshot_expand Nat.eq_dec snapshot_test_access snapshot_test_join
    snapshot_calculated snapshot_test_start = Some (snapshot_calculated_output,snapshot_test_final).
Proof. reflexivity. Qed.
Example snapshot_common_tagged_word :
  lr_snapshot_resource_word snapshot_actual = lr_snapshot_resource_word snapshot_calculated.
Proof. reflexivity. Qed.
Example snapshot_join_operands_are_derived :
  lr_fetch_resource_word snapshot_actual_output = lr_fetch_resource_word snapshot_calculated_output /\
  snapshot_test_final = snapshot_test_final.
Proof.
  eapply lr_snapshot_common_word_expansion.
  - exact snapshot_common_tagged_word.
  - exact snapshot_actual_expands.
  - exact snapshot_calculated_expands.
Qed.
Example snapshot_identical_shadow_miss_counts :
  lr_fetch_shadow_misses snapshot_test_hit snapshot_test_access snapshot_test_join
    0 snapshot_actual_output =
  lr_fetch_shadow_misses snapshot_test_hit snapshot_test_access snapshot_test_join
    0 snapshot_calculated_output.
Proof.
  exact (lr_snapshot_common_word_misses Nat.eq_dec snapshot_test_access snapshot_test_join
    snapshot_test_hit snapshot_actual snapshot_calculated snapshot_test_start
    snapshot_actual_output snapshot_test_final snapshot_calculated_output snapshot_test_final
    snapshot_common_tagged_word snapshot_actual_expands snapshot_calculated_expands).
Qed.
Example snapshot_global_cache_matches_expanded_calculation :
  lr_fetch_cache_fold snapshot_test_access snapshot_test_join 0 snapshot_actual_output = 3.
Proof.
  exact (lr_snapshot_expanded_cache Nat.eq_dec snapshot_test_access snapshot_test_join
    snapshot_actual snapshot_test_start snapshot_actual_output snapshot_test_final snapshot_actual_expands).
Qed.

Example snapshot_duplicate_live_id_fails :
  lr_snapshot_expand Nat.eq_dec snapshot_test_access snapshot_test_join
    [LRSnapshotIssue 7 0;LRSnapshotIssue 7 1] snapshot_test_start = None.
Proof. reflexivity. Qed.
Example snapshot_missing_id_fails :
  lr_snapshot_expand Nat.eq_dec snapshot_test_access snapshot_test_join
    [LRSnapshotRetire 7] snapshot_test_start = None.
Proof. reflexivity. Qed.
Example snapshot_stale_retirement_fails :
  lr_snapshot_expand Nat.eq_dec snapshot_test_access snapshot_test_join
    [LRSnapshotIssue 7 0;LRSnapshotRetire 7;LRSnapshotRetire 7] snapshot_test_start = None.
Proof. reflexivity. Qed.
Example snapshot_idles_do_not_hide_stale_id :
  lr_snapshot_expand Nat.eq_dec snapshot_test_access snapshot_test_join
    [LRSnapshotIdle;LRSnapshotIssue 7 0;LRSnapshotIdle;LRSnapshotRetire 7;
     LRSnapshotIdle;LRSnapshotControl 7] snapshot_test_start = None.
Proof. reflexivity. Qed.
Example snapshot_repeated_address_has_distinct_occurrences :
  exists final,
    lr_snapshot_expand Nat.eq_dec snapshot_test_access snapshot_test_join
      [LRSnapshotIssue 7 0;LRSnapshotIssue 8 0;LRSnapshotRetire 7;LRSnapshotRetire 8]
      snapshot_test_start = Some ([LRFetch 0;LRFetch 0;LRFetchRetire 1;LRFetchRetire 2],final).
Proof. eexists; reflexivity. Qed.
Example snapshot_retirement_removes_only_its_own_entry :
  exists final,
    lr_snapshot_expand Nat.eq_dec snapshot_test_access snapshot_test_join
      [LRSnapshotIssue 7 0;LRSnapshotIssue 8 1;LRSnapshotRetire 7]
      snapshot_test_start = Some ([LRFetch 0;LRFetch 1;LRFetchRetire 1],final) /\
    lr_snapshot_saved final 7 = None /\ lr_snapshot_saved final 8 = Some 3.
Proof. eexists. repeat split; reflexivity. Qed.
Example snapshot_nonempty_initial_pending_table :
  exists final,
    lr_snapshot_expand Nat.eq_dec snapshot_test_access snapshot_test_join [LRSnapshotControl 99]
      {| lr_snapshot_cache := 10;
         lr_snapshot_saved := lr_snapshot_write Nat.eq_dec (fun _ => None) 99 (Some 4) |} =
      Some ([LRFetchControl 4],final) /\ lr_snapshot_cache final = 10 /\
      lr_snapshot_saved final 99 = None.
Proof. eexists. repeat split; reflexivity. Qed.

Print Assumptions snapshot_join_operands_are_derived.
Print Assumptions snapshot_identical_shadow_miss_counts.
Print Assumptions snapshot_global_cache_matches_expanded_calculation.
Example snapshot_other_schedule_success_is_derived :
  exists events,
    lr_snapshot_expand Nat.eq_dec snapshot_test_access snapshot_test_join
      snapshot_calculated snapshot_test_start = Some (events,snapshot_test_final) /\
    lr_fetch_resource_word snapshot_actual_output = lr_fetch_resource_word events.
Proof.
  exact (lr_snapshot_common_word_success Nat.eq_dec snapshot_test_access snapshot_test_join
    snapshot_actual snapshot_calculated snapshot_test_start snapshot_actual_output snapshot_test_final
    snapshot_common_tagged_word snapshot_actual_expands).
Qed.
Example snapshot_expansion_preserves_logical_rounds :
  lr_fetch_round_count snapshot_actual_output = lr_snapshot_round_count snapshot_actual.
Proof.
  exact (lr_snapshot_expanded_round_count Nat.eq_dec snapshot_test_access snapshot_test_join
    snapshot_actual snapshot_test_start snapshot_actual_output snapshot_test_final snapshot_actual_expands).
Qed.
Print Assumptions snapshot_other_schedule_success_is_derived.
