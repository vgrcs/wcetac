(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   The age/value cache predicate is separate from structural core admission.
   These witnesses retain that boundary and cover global/saved preservation
   across fresh issue, FI progression, decode, execute and retirement. *)
From Stdlib Require Import List ZArith Lia.
From WcetProof Require Import RegisterIdentity CacheLRU MachineRoundCore MachineRoundCache
  MachineRoundCoreTests.
Import ListNotations.
Local Open Scope Z_scope.

Lemma cache_test_advance_preserves model core :
  machine_round_caches_wf model core ->
  machine_round_caches_wf model (round_test_advance model core).
Proof.
  intros Hcache. unfold round_test_advance.
  destruct (machine_prepare_round model core) as [prepared|reason] eqn:Hprepare; [|exact Hcache].
  exact (machine_prepare_round_caches_wf _ _ _ Hcache Hprepare).
Qed.

Example cache_initial_and_generated_snapshot_are_admitted :
  machine_round_caches_wf round_test_model round_test_cold /\
  machine_round_caches_wf round_test_model round_test_first_miss.
Proof. split; [apply machine_round_initial_caches_wf|].
  apply cache_test_advance_preserves, machine_round_initial_caches_wf.
Qed.

Example cache_five_stage_preparations_preserve_saved_cache_admission :
  machine_round_caches_wf round_test_model
    (round_test_advance round_test_model
      (round_test_advance round_test_model
        (round_test_advance round_test_model round_test_di))).
Proof. repeat apply cache_test_advance_preserves. apply machine_round_initial_caches_wf. Qed.

Definition cache_bad_age : machine_round_cache :=
  fun address => if Z.eqb address 0 then Some (2%nat,0) else None.
Definition cache_bad_value : machine_round_cache :=
  fun address => if Z.eqb address 0 then Some (0%nat,99) else None.
Definition cache_global_only core cache :=
  MachineRoundCore (round_core_registers core) (round_core_fetch_pc core)
    (round_core_slots core) (round_core_next_issue core) (round_core_next_request core)
    cache (round_core_service core).

Example cache_age_at_capacity_is_not_a_semantic_cache :
  machine_round_core_admitted round_test_model (cache_global_only round_test_cold cache_bad_age) = true /\
  ~ machine_round_caches_wf round_test_model (cache_global_only round_test_cold cache_bad_age).
Proof.
  split; [vm_compute; reflexivity|]. intros [Hglobal _].
  destruct (Hglobal 0 2%nat 0 eq_refl) as [Hage _]. simpl in Hage; lia.
Qed.

Definition cache_bad_snapshot_task := MachineRoundTask (InstructionOccurrence 0 0) 4
  RoundDI round_test_zero [] cache_bad_value.
Definition cache_bad_snapshot_core := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive cache_bad_snapshot_task)
    (RoundReusable RoundReady) (RoundReusable RoundReady)) 1 4.

Example cache_valid_global_does_not_justify_corrupted_saved_value :
  machine_round_core_admitted round_test_model cache_bad_snapshot_core = true /\
  machine_round_cache_wf round_test_model (round_core_cache cache_bad_snapshot_core) /\
  ~ machine_round_caches_wf round_test_model cache_bad_snapshot_core.
Proof.
  split; [vm_compute; reflexivity|]. split; [intros address age value H; discriminate|].
  intros [_ Hslots]. inversion Hslots as [|slot rest Hsaved Hrest].
  destruct (Hsaved 0 0%nat 99 eq_refl) as [_ Hvalue]. discriminate.
Qed.

Print Assumptions cache_five_stage_preparations_preserve_saved_cache_admission.
Print Assumptions cache_valid_global_does_not_justify_corrupted_saved_value.
