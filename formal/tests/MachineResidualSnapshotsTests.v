(* SPDX-License-Identifier: BSD-3-Clause
   Snapshot-table support and payload instrumentation, including arbitrary
   nonempty entry. The nat cache below tests table mechanics only; no cache
   containment or timing theorem is asserted for its synthetic operations. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity CacheLRU LRFetchSemantics LRFetchSnapshots
  MachineProgram MachineRoundCore MachineRoundOrdering MachineRoundOwnership MachineStructuralInvariant
  MachineRoundFetch MachineResidualSnapshots MachineResidualProjection MachineProgramOccurrences
  MachineResidualSeedTests MachineResidualProjectionTests MachineProgramTests.
Import ListNotations.
Local Open Scope nat_scope.

Definition snapshot_test_access (cache : nat) (address : Z) := cache + Z.to_nat address + 1.
Definition snapshot_test_join := Nat.add.
Definition snapshot_test_entry : @lr_snapshot_state nat nat :=
  {| lr_snapshot_cache := 10;
     lr_snapshot_saved := fun serial => if Nat.eq_dec serial 0 then Some 7 else None |}.
Definition snapshot_test_after : @lr_snapshot_state nat nat :=
  {| lr_snapshot_cache := 22;
     lr_snapshot_saved := lr_snapshot_write Nat.eq_dec
       (lr_snapshot_write Nat.eq_dec (lr_snapshot_saved snapshot_test_entry) 1 (Some 15)) 0 None |}.

Example snapshot_test_entry_support : machine_snapshot_interval snapshot_test_entry 0 1.
Proof.
  split; [lia|]. intro serial; simpl. destruct (Nat.eq_dec serial 0) as [->|Hneq].
  - split; [intros _; lia|intros _; eauto].
  - split; [intros [value H]; discriminate|lia].
Qed.

Example snapshot_nonempty_source_word :
  machine_prepared_snapshot_word projection_prepared =
    [LRSnapshotIssue 1 4%Z; LRSnapshotRetire 0].
Proof. reflexivity. Qed.

Example snapshot_nonempty_computed_values :
  lr_snapshot_expand Nat.eq_dec snapshot_test_access snapshot_test_join
    (machine_prepared_snapshot_word projection_prepared) snapshot_test_entry =
    Some ([LRFetch 4%Z;LRFetchRetire 7],snapshot_test_after).
Proof. reflexivity. Qed.

Example snapshot_postaccess_saved_retired_removed :
  lr_snapshot_cache snapshot_test_after = 22 /\
  lr_snapshot_saved snapshot_test_after 1 = Some 15 /\
  lr_snapshot_saved snapshot_test_after 0 = None.
Proof. repeat split; reflexivity. Qed.

Example snapshot_actual_nonempty_expansion_is_derived :
  exists outputs after,
    lr_snapshot_expand Nat.eq_dec snapshot_test_access snapshot_test_join
      (machine_prepared_snapshot_word projection_prepared) snapshot_test_entry = Some (outputs,after) /\
    machine_snapshot_interval after 1 2.
Proof.
  change (exists outputs after,
    lr_snapshot_expand Nat.eq_dec snapshot_test_access snapshot_test_join
      (machine_prepared_snapshot_word projection_prepared) snapshot_test_entry = Some (outputs,after) /\
    machine_snapshot_interval after (0+length (MachineRoundPrefix.machine_round_observed_retires projection_prepared))
      (round_core_next_issue (machine_round_prepared_after projection_prepared))).
  eapply machine_prepared_snapshot_expands.
  - exact (proj1 projection_actual_nonempty_fetch_retire).
  - exact (machine_structural_ordered _ _ residual_test_entry_structural).
  - exact residual_test_entry_owned.
  - exact snapshot_test_entry_support.
Qed.

Example snapshot_duplicate_live_issue_fails :
  lr_snapshot_expand Nat.eq_dec snapshot_test_access snapshot_test_join
    [LRSnapshotIssue 0 4%Z;LRSnapshotRetire 0] snapshot_test_entry = None.
Proof. reflexivity. Qed.

Example snapshot_missing_retirement_fails :
  lr_snapshot_expand Nat.eq_dec snapshot_test_access snapshot_test_join
    [LRSnapshotIdle;LRSnapshotRetire 1] snapshot_test_entry = None.
Proof. reflexivity. Qed.

Example snapshot_common_word_allows_different_idle_placement :
  exists calculated,
    lr_snapshot_expand Nat.eq_dec snapshot_test_access snapshot_test_join
      [LRSnapshotIdle;LRSnapshotIssue 1 4%Z;LRSnapshotIdle;LRSnapshotRetire 0]
      snapshot_test_entry = Some (calculated,snapshot_test_after) /\
    LRFetchAlignment.lr_fetch_resource_word [LRFetch 4%Z;LRFetchRetire 7] =
      LRFetchAlignment.lr_fetch_resource_word calculated.
Proof.
  eapply lr_snapshot_common_word_success with
    (actual:=machine_prepared_snapshot_word projection_prepared).
  - reflexivity.
  - exact snapshot_nonempty_computed_values.
Qed.

Definition snapshot_exit_after : @lr_snapshot_state nat nat :=
  {| lr_snapshot_cache:=17;
     lr_snapshot_saved:=lr_snapshot_write Nat.eq_dec (lr_snapshot_saved snapshot_test_entry) 0 None |}.

Example snapshot_concrete_retirement_payload_can_differ :
  lr_fetch_run (@cache_hit Z Z) (machine_fetch_access mpt_model)
    (round_core_model_theta mpt_model) (round_core_model_rho mpt_model) (round_core_model_request_size mpt_model)
    [LRFetchIdle;LRFetchRetire 7] (machine_fetch_view mpt_at_exit) (machine_fetch_view projection_exit_after).
Proof.
  eapply machine_prepared_expansion_actual_run with
    (prepared:=projection_exit_prepared)(must_access:=snapshot_test_access)(must_join:=snapshot_test_join)
    (state:=snapshot_test_entry)(last:=snapshot_exit_after).
  - reflexivity.
  - exact (proj1 (machine_tick_fetch_projection mpt_model mpt_at_exit projection_exit_after eq_refl)).
Qed.

Example snapshot_empty_pending_prefix_has_no_publication :
  lr_snapshot_expand Nat.eq_dec snapshot_test_access snapshot_test_join [] snapshot_test_entry =
    Some ([],snapshot_test_entry).
Proof. reflexivity. Qed.

Print Assumptions snapshot_actual_nonempty_expansion_is_derived.
Print Assumptions snapshot_concrete_retirement_payload_can_differ.

Definition snapshot_second_core := machine_round_set_service (machine_round_prepared_after projection_prepared)
  (round_core_service residual_test_core).
Definition snapshot_second_prepared := match machine_prepare_round projection_model snapshot_second_core with
| RoundCoreSuccess prepared => prepared
| RoundCoreUnknown _ => MachineRoundPrepared snapshot_second_core snapshot_second_core None [] end.
Definition snapshot_second_final := machine_round_set_service (machine_round_prepared_after snapshot_second_prepared)
  (round_core_service residual_test_core).
Definition snapshot_two_steps :=
  [machine_residual_preparation_view projection_model residual_test_core projection_prepared;
   machine_residual_preparation_view projection_model snapshot_second_core snapshot_second_prepared].

Example snapshot_finite_native_prefix_support :
  exists outputs after,
    lr_snapshot_expand Nat.eq_dec snapshot_test_access snapshot_test_join
      (machine_residual_snapshot_words (machine_program_address projection_program) snapshot_two_steps)
      snapshot_test_entry = Some (outputs,after) /\
    machine_snapshot_interval after 1 3.
Proof.
  change (exists outputs after,
    lr_snapshot_expand Nat.eq_dec snapshot_test_access snapshot_test_join
      (machine_residual_snapshot_words (machine_program_address projection_program) snapshot_two_steps)
      snapshot_test_entry = Some (outputs,after) /\
    machine_snapshot_interval after
      (0+length(flat_map MachineResidualSchedule.residual_retires snapshot_two_steps))
      (round_core_next_issue snapshot_second_final)).
  eapply machine_program_trace_snapshot_expands with
    (program:=projection_program)(parameters:=residual_test_model)(core:=residual_test_core).
  - reflexivity.
  - econstructor; [exact (proj1 projection_actual_nonempty_fetch_retire)|].
    econstructor; [reflexivity|constructor].
  - exact (proj1 projection_nonempty_source_alignment).
  - exact (machine_structural_ordered _ _ residual_test_entry_structural).
  - exact residual_test_entry_owned.
  - exact snapshot_test_entry_support.
Qed.

Print Assumptions snapshot_finite_native_prefix_support.
