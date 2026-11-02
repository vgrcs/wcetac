(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Whole-round cache shape and saved-cache checks, using the existing actual
   blocking run witness. Exact shape does not assert snapshot provenance. *)
From Stdlib Require Import List ZArith QArith Lia.
From WcetProof Require Import RegisterIdentity CacheLRU CacheRepresentation
  MachineRoundCore MachineRoundCache MachineRoundExactCache
  MachineBlocking MachineBlockingSoundness MachineBlockingPreservation
  MachineBlockingSoundnessTests.
Import ListNotations.
Local Open Scope Z_scope.

Example mec_initial_exact : machine_round_exact_caches_wf mbs_model mbs_initial.
Proof. apply machine_round_initial_exact_caches_wf. Qed.

Example mec_pending_resume_preserves_exact_caches : machine_round_exact_caches_wf mbs_model mbs_resumed.
Proof. eapply machine_resume_preserves_exact_caches;
  eauto using mec_initial_exact,mbs_generated_resume_executes. Qed.

Example mec_same_generated_run_has_exact_caches : machine_round_exact_caches_wf mbs_model mbs_idle.
Proof. eapply machine_admitted_run_preserves_exact_caches;
  eauto using mec_initial_exact,mbs_two_round_run. Qed.

Example mec_public_transition_preserves_exact_caches :
  machine_round_exact_caches_wf mbs_model (machine_blocking_core (MachineBoundary mbs_resumed)).
Proof.
  eapply machine_transition_preserves_exact_caches with
    (before:=MachineAwait mbs_initial) (input:=Some mbs_departure).
  - exact mec_initial_exact.
  - cbn [machine_transition]; now rewrite mbs_generated_resume_executes.
Qed.

Example mec_late_resume_shape_does_not_establish_service :
  exists after, machine_resume_round mbs_model mbs_initial mbs_late_departure=Some after /\
    machine_round_exact_caches_wf mbs_model after.
Proof.
  destruct mbs_late_departure_can_resume_operationally as [after Hresume].
  exists after; split; [exact Hresume|].
  eapply machine_resume_preserves_exact_caches; eauto using mec_initial_exact.
Qed.

Definition mec_gap address := if Z.eq_dec address 0 then Some(1%nat,0) else None.
Lemma mec_gap_not_exact capacity : ~cache_exact_representation capacity (fun x:Z=>x) mec_gap.
Proof.
  intros H. destruct(cache_exact_has_younger _ _ _ 0 1 0 0 H eq_refl ltac:(lia))
    as[address[value Hlookup]].
  unfold mec_gap in Hlookup; destruct(Z.eq_dec address 0); discriminate.
Qed.
Definition mec_gap_task := MachineRoundTask (InstructionOccurrence 0 0) 4 RoundMissFI
  mbs_registers [] mec_gap.
Definition mec_gap_saved := MachineRoundCore mbs_registers 4
  (MachineRoundSlots (RoundActive mec_gap_task) (RoundReusable RoundReady) (RoundReusable RoundReady))
  1 0 (fun _=>None) (round_core_service mbs_initial).

Example mec_core_admission_does_not_check_saved_exact_shape :
  machine_round_core_admitted mbs_model mec_gap_saved=true /\
  ~machine_round_exact_caches_wf mbs_model mec_gap_saved.
Proof.
  split; [vm_compute; reflexivity|].
  intros[_ Hslots]. inversion Hslots as [|head rest Hhead Hrest]; subst.
  exact(mec_gap_not_exact _ Hhead).
Qed.

Example mec_arbitrary_exact_snapshot_needs_no_producer_history entries :
  cache_stack_admittedb Z.eq_dec Z.eq_dec (round_core_model_capacity mbs_model)
    (fun x:Z=>x) entries=true ->
  machine_round_slot_exact_cache_wf mbs_model
    (RoundActive (MachineRoundTask (InstructionOccurrence 99 0) 4 RoundDI mbs_registers []
      (cache_stack_lookup Z.eq_dec entries))).
Proof. apply cache_stack_admission_sound. Qed.

Print Assumptions mec_same_generated_run_has_exact_caches.
Print Assumptions mec_core_admission_does_not_check_saved_exact_shape.
