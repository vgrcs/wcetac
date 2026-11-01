(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   The executable round derives its cache classification and emitted word.
   A service-valid miss projects to LRFetchSemantics, reusing the independent
   generated-history fixture and its checked service contract.
   These are finite ordinary-fragment witnesses, not a full WCET theorem. *)
From Stdlib Require Import List ZArith QArith Qminmax Lqa.
From WcetProof Require Import RegisterIdentity CacheLRU LRService LRSemantics
  LRPendingEvents LRFetchSemantics LRFetchLRU LRRoundHistory MachineRoundCore
  MachineBlocking MachineBlockingSoundness MachineBlockingTests
  MachineBlockingSoundnessTests MachineRoundFetch.
Import ListNotations.
Local Open Scope Q_scope.

Example mf_cold_word_is_computed_access :
  machine_fetch_word mb_model mb_initial = [LRFetch 0%Z].
Proof. vm_compute; reflexivity. Qed.

Example mf_warm_word_keeps_same_resource :
  machine_fetch_word mb_model mb_warm = [LRFetch 0%Z].
Proof. vm_compute; reflexivity. Qed.

Example mf_classification_is_computed_from_each_cache :
  cache_hit (round_core_cache mb_initial) 0%Z = false /\
  cache_hit (round_core_cache mb_warm) 0%Z = true.
Proof. vm_compute; split; reflexivity. Qed.

Example mf_absent_fetch_projects_one_idle :
  machine_fetch_word mb_model mb_drained = [LRFetchIdle].
Proof. vm_compute; reflexivity. Qed.

Example mf_computed_fetch_precedes_saved_retirement :
  machine_fetch_word mb_model mb_retiring =
    [LRFetch 4%Z; LRFetchRetire mb_warm_cache].
Proof. vm_compute; reflexivity. Qed.

Example mf_retirement_does_not_charge_an_extra_round :
  lr_fetch_round_count (machine_fetch_word mb_model mb_retiring) = 1%nat.
Proof. vm_compute; reflexivity. Qed.

Definition mf_warm_after :=
  match machine_begin_round mb_model mb_warm with
  | RoundCoreSuccess (MachineBoundary after) => after | _ => mb_warm end.
Definition mf_idle_after core :=
  match machine_begin_round mb_model core with
  | RoundCoreSuccess (MachineBoundary after) => after | _ => core end.

Example mf_computed_hit_projects_to_actual_fetch_semantics :
  machine_fetch_actual_run mb_model (machine_fetch_word mb_model mb_warm)
    mb_warm mf_warm_after.
Proof. apply (proj1 (machine_tick_fetch_projection mb_model mb_warm mf_warm_after ltac:(vm_compute; reflexivity))). Qed.

Example mf_computed_idle_projects_to_actual_fetch_semantics :
  machine_fetch_actual_run mb_model (machine_fetch_word mb_model mb_drained)
    mb_drained (mf_idle_after mb_drained).
Proof. apply (proj1 (machine_tick_fetch_projection mb_model mb_drained (mf_idle_after mb_drained) ltac:(vm_compute; reflexivity))). Qed.

Example mf_generated_service_resume_projects_computed_miss :
  machine_fetch_actual_run mbs_model (machine_fetch_word mbs_model mbs_initial)
    mbs_initial mbs_resumed.
Proof.
  apply (proj1 (machine_generated_resume_fetch_projection mbs_model mbs_trace []
    mbs_initial mbs_departure mbs_resumed
    ltac:(vm_compute; discriminate) ltac:(vm_compute; reflexivity)
    ltac:(vm_compute; reflexivity) (mbs_singleton_coherent _) (mbs_singleton_unique _)
    (machine_history_initial _ _ _ _) mbs_pending_contract_holds
    mbs_departure_is_actual mbs_generated_resume_executes)).
Qed.

Example mf_generated_two_round_word :
  machine_fetch_execution mbs_model mbs_trace [] mbs_initial
    [Some mbs_departure;None] [mbs_request] mbs_idle [LRFetch 0%Z;LRFetchIdle].
Proof.
  change (machine_fetch_execution mbs_model mbs_trace [] mbs_initial
    [Some mbs_departure;None] [mbs_request] mbs_idle
    (machine_fetch_word mbs_model mbs_initial ++
      machine_fetch_word mbs_model mbs_resumed ++ [])).
  econstructor; [exact mbs_pending_contract_holds|exact mbs_departure_is_actual|
    exact mbs_generated_resume_executes|].
  econstructor; [exact mbs_generated_idle_executes|constructor].
Qed.

Example mf_generated_rounds_project_without_cache_classification_evidence :
  machine_fetch_actual_run mbs_model [LRFetch 0%Z;LRFetchIdle] mbs_initial mbs_idle.
Proof.
  apply (proj1 (machine_fetch_execution_projects mbs_model mbs_trace [] mbs_initial
    [Some mbs_departure;None] [mbs_request] mbs_idle [LRFetch 0%Z;LRFetchIdle]
    ltac:(vm_compute; discriminate) ltac:(vm_compute; reflexivity)
    ltac:(vm_compute; reflexivity) (mbs_singleton_coherent _) (mbs_singleton_unique _)
    mf_generated_two_round_word (machine_history_initial _ _ _ _))).
Qed.

Definition mf_initial_shadow : @lr_fetch_shadow_state machine_round_cache :=
  {| lr_fetch_shadow_cache := cache_empty; lr_fetch_upper_clock := 0 |}.

Example mf_generated_word_has_coordinated_cache_and_clock_bound :
  lr_lru_covers 1 1
    (lr_lru_shadow_run Z.eq_dec Z.eq_dec 4 (fun address : Z => address) 2
      [LRFetch 0%Z;LRFetchIdle] mf_initial_shadow) (machine_fetch_view mbs_idle).
Proof.
  eapply (machine_generated_execution_cache_timing mbs_model mbs_trace [] mbs_initial
    [Some mbs_departure;None] [mbs_request] mbs_idle [LRFetch 0%Z;LRFetchIdle] 2
    mf_initial_shadow); try (vm_compute; reflexivity || discriminate).
  - apply mbs_singleton_coherent.
  - apply mbs_singleton_unique.
  - exact mf_generated_two_round_word.
  - apply machine_history_initial.
  - split; [apply cache_empty_contains|].
    split; vm_compute; discriminate.
Qed.

Example mf_two_idle_rounds_compose_without_a_supplied_schedule :
  machine_fetch_actual_run mb_model [LRFetchIdle; LRFetchIdle]
    mb_drained (mf_idle_after (mf_idle_after mb_drained)).
Proof.
  change (machine_fetch_actual_run mb_model ([LRFetchIdle] ++ [LRFetchIdle])
    mb_drained (mf_idle_after (mf_idle_after mb_drained))).
  eapply machine_fetch_run_app with (middle := mf_idle_after mb_drained).
  - exact mf_computed_idle_projects_to_actual_fetch_semantics.
  - apply (proj1 (machine_tick_fetch_projection mb_model (mf_idle_after mb_drained)
      (mf_idle_after (mf_idle_after mb_drained)) ltac:(vm_compute; reflexivity))).
Qed.

Example mf_unknown_has_no_completed_round_projection :
  machine_fetch_word mb_pc_model (machine_round_initial mb_pc_model mb_registers 0%Z) = [] /\
  machine_begin_round mb_pc_model (machine_round_initial mb_pc_model mb_registers 0%Z) =
    RoundCoreUnknown RoundUnsupportedInstruction.
Proof. vm_compute; split; reflexivity. Qed.

Print Assumptions mf_generated_service_resume_projects_computed_miss.
Print Assumptions mf_generated_rounds_project_without_cache_classification_evidence.
Print Assumptions mf_generated_word_has_coordinated_cache_and_clock_bound.
Print Assumptions mf_two_idle_rounds_compose_without_a_supplied_schedule.
