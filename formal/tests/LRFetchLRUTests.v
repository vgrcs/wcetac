(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith List Arith Lqa.
From WcetProof Require Import LRArithmetic LRService LRClock LRSemantics
  CacheLRU LRFetchSemantics LRFetchAlignment LRFetchLRU CacheLRUTests LRFetchSemanticsTests.
Import ListNotations.
Local Open Scope Q_scope.

Definition lru_test_events : list (@lr_fetch_event nat (@age_cache nat nat)) :=
  [LRFetch 0%nat;LRFetch 2%nat;LRFetchRetire cache_empty;LRFetchControl cache_empty;LRFetchIdle].
Definition lru_test_initial : @lr_fetch_concrete_state (@age_cache nat nat) :=
  lr_fetch_initial 1 test_old_cache.
Definition lru_test_shadow : @lr_fetch_shadow_state (@age_cache nat nat) :=
  lr_fetch_initial_shadow test_old_cache.
Definition lru_test_final : @lr_fetch_concrete_state (@age_cache nat nat) :=
  {| lr_fetch_concrete_cache := test_concrete_access (test_concrete_access test_old_cache 0%nat) 2%nat;
     lr_fetch_service := {| lr_service_clock := 3;
       lr_service_block := lr_service_block (lr_service_initial 1) |} |}.

Lemma lru_test_initial_admission : cache_admitted 3 test_instruction test_old_cache.
Proof.
  apply cache_bucket_admission; [reflexivity|].
  intros line [<-|[<-|[<-|[]]]] address value [Hentry|[]]; inversion Hentry; reflexivity.
Qed.
Lemma lru_test_boundaries_admitted : lr_lru_events_admitted 3 test_instruction lru_test_events.
Proof.
  unfold lr_lru_events_admitted, lru_test_events.
  constructor; [exact I|]. constructor; [exact I|].
  constructor; [apply cache_empty_admitted|].
  constructor; [apply cache_empty_admitted|]. constructor; [exact I|constructor].
Qed.

Example lru_run_two_concrete_hits_with_boundary_and_idle :
  lr_lru_run Nat.eq_dec 3 test_instruction 1 1 1
    lru_test_events lru_test_initial lru_test_final.
Proof.
  unfold lr_lru_run, lru_test_events, lru_test_initial, lru_test_final, lr_fetch_initial.
  econstructor; [apply lr_fetch_hit_step; reflexivity|].
  econstructor; [apply lr_fetch_hit_step; reflexivity|].
  econstructor; [apply lr_fetch_retire_step|].
  econstructor; [apply lr_fetch_control_step|].
  econstructor; [apply lr_fetch_idle_step|]. constructor.
Qed.
Example lru_concrete_hits_abstract_forgets_old_line :
  lr_fetch_actual_misses cache_hit test_concrete_access test_old_cache lru_test_events = 0%nat /\
  lr_lru_shadow_misses Nat.eq_dec Nat.eq_dec 3 test_instruction test_old_cache lru_test_events = 1%nat.
Proof. split; reflexivity. Qed.
Example lru_instantiated_joint_bound :
  lr_lru_covers 1 1
    (lr_lru_shadow_run Nat.eq_dec Nat.eq_dec 3 test_instruction 2 lru_test_events lru_test_shadow)
    lru_test_final.
Proof.
  eapply lr_lru_run_sound with (requestSize:=1) (upperSize:=1) (before:=lru_test_initial).
  - apply Qle_bool_iff; reflexivity.
  - vm_compute; reflexivity.
  - apply Qle_bool_iff; reflexivity.
  - apply Qle_bool_iff; reflexivity.
  - apply Qle_refl.
  - exact lru_run_two_concrete_hits_with_boundary_and_idle.
  - apply lr_fetch_initial_covers, cache_information_refl.
Qed.
Example lru_actual_clock_from_counted_ledger :
  lr_service_clock (lr_fetch_service lru_test_final) <= 4 /\
  lr_service_envelope 1 1 (lr_fetch_service lru_test_final) <= 4.
Proof.
  exact (lr_lru_counted_bound Nat.eq_dec Nat.eq_dec 3 test_instruction
    1 1 1 1 2 lru_test_events lru_test_initial lru_test_final lru_test_shadow
    ltac:(apply Qle_bool_iff; reflexivity) ltac:(vm_compute; reflexivity)
    ltac:(apply Qle_bool_iff; reflexivity) ltac:(apply Qle_bool_iff; reflexivity)
    ltac:(apply Qle_refl) lru_run_two_concrete_hits_with_boundary_and_idle
    ltac:(apply lr_fetch_initial_covers, cache_information_refl)).
Qed.
Example lru_run_preserves_immutable_instruction address :
  cache_read test_instruction (lr_fetch_concrete_cache lru_test_final) address = test_instruction address /\
  cache_read test_instruction
    (lr_fetch_shadow_cache
      (lr_lru_shadow_run Nat.eq_dec Nat.eq_dec 3 test_instruction 2 lru_test_events lru_test_shadow))
    address = test_instruction address.
Proof.
  eapply lr_lru_run_instruction_immutable.
  - exact lru_run_two_concrete_hits_with_boundary_and_idle.
  - exact lru_test_initial_admission.
  - exact lru_test_boundaries_admitted.
  - exact lru_test_initial_admission.
Qed.

Definition lru_cold_after_fetch : @lr_fetch_concrete_state (@age_cache nat nat) :=
  {| lr_fetch_concrete_cache := test_concrete_access cache_empty 0%nat;
     lr_fetch_service := {| lr_service_clock := 1;
       lr_service_block := lr_busy_extend 1 (lr_service_block (lr_service_initial 1)) 0 1 |} |}.
Example lru_cold_actual_request_service :
  lr_lru_run Nat.eq_dec 3 test_instruction 1 1 1 [LRFetch 0%nat]
    (lr_lru_cold 1) lru_cold_after_fetch.
Proof.
  econstructor; [|constructor].
  apply lr_fetch_miss_step; [reflexivity|].
  apply lr_service_request_step with (finish:=1) (lastFinish:=1) (served:=fetch_packet_service).
  - apply Qle_bool_iff; reflexivity.
  - apply lr_service_initial_work_nonnegative.
  - apply Qle_refl.
  - exact fetch_packet_contract.
  - exact fetch_packet_completion.
Qed.
Example lru_cold_rounded_bound :
  lr_service_clock (lr_fetch_service lru_cold_after_fetch) <= 2 /\
  lr_service_envelope 1 1 (lr_fetch_service lru_cold_after_fetch) <= 2.
Proof.
  exact (lr_lru_rounded_cold_bound Nat.eq_dec Nat.eq_dec 3 test_instruction
    1 1 1 1 [LRFetch 0%nat] lru_cold_after_fetch
    ltac:(apply Qle_bool_iff; reflexivity) ltac:(vm_compute; reflexivity)
    ltac:(apply Qle_refl) lru_cold_actual_request_service).
Qed.
Example lru_zero_capacity_initial_is_admitted :
  cache_admitted 0 test_instruction (lr_fetch_concrete_cache (@lr_lru_cold nat nat 1)) /\
  cache_admitted 0 test_instruction (lr_fetch_shadow_cache (@lr_lru_cold_shadow nat nat)) /\
  lr_service_work_nonnegative (lr_fetch_service (@lr_lru_cold nat nat 1)).
Proof. apply lr_lru_cold_admitted. Qed.

Print Assumptions lru_instantiated_joint_bound.
Print Assumptions lru_actual_clock_from_counted_ledger.
Print Assumptions lru_run_preserves_immutable_instruction.
Print Assumptions lru_cold_rounded_bound.

Definition lru_retimed_events : list (@lr_fetch_event nat (@age_cache nat nat)) :=
  [LRFetchIdle;LRFetch 0%nat;LRFetchIdle;LRFetch 2%nat;
   LRFetchRetire cache_empty;LRFetchControl cache_empty;LRFetchIdle;LRFetchIdle].
Example lru_retimed_resource_word :
  lr_fetch_resource_word lru_test_events = lr_fetch_resource_word lru_retimed_events /\
  (lr_fetch_round_count lru_test_events <= lr_fetch_round_count lru_retimed_events)%nat.
Proof. split; [reflexivity|repeat constructor]. Qed.
Example lru_retimed_cache_and_clock_sound :
  lr_lru_covers 1 1
    (lr_lru_shadow_run Nat.eq_dec Nat.eq_dec 3 test_instruction 2 lru_retimed_events lru_test_shadow)
    lru_test_final.
Proof.
  eapply lr_lru_retimed_run_sound with
    (requestSize:=1) (upperSize:=1) (actual:=lru_test_events) (before:=lru_test_initial).
  - apply Qle_bool_iff; reflexivity.
  - vm_compute; reflexivity.
  - apply Qle_bool_iff; reflexivity.
  - apply Qle_bool_iff; reflexivity.
  - apply Qle_refl.
  - exact lru_run_two_concrete_hits_with_boundary_and_idle.
  - apply lr_fetch_initial_covers, cache_information_refl.
  - exact (proj1 lru_retimed_resource_word).
  - exact (proj2 lru_retimed_resource_word).
Qed.
Example lru_retimed_idle_placement_changes_only_clock :
  lr_fetch_upper_clock
    (lr_lru_shadow_run Nat.eq_dec Nat.eq_dec 3 test_instruction 2 lru_retimed_events lru_test_shadow) == 7 /\
  lr_service_clock (lr_fetch_service lru_test_final) == 3 /\
  lr_lru_shadow_misses Nat.eq_dec Nat.eq_dec 3 test_instruction test_old_cache lru_retimed_events = 1%nat.
Proof. repeat split; reflexivity. Qed.
Print Assumptions lru_retimed_cache_and_clock_sound.
