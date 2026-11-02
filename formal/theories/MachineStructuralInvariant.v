(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Composition of independently proved representation, phase ordering and
   exact-cache invariants. This is the structural part of machine_wf, not a
   claim of complete sequential operand or saved-snapshot provenance. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import MachineRoundCore MachineRoundPreservation
  MachineBlocking MachineBlockingSoundness MachineBlockingPreservation
  MachineRoundOrdering MachineRoundPrefix MachineRoundExactCache MachineClockNormalization
  MachineRoundOwnership MachineRoundOwnershipTransitions.

Record machine_structural_wf model core : Prop := {
  machine_structural_admitted : machine_round_core_admitted model core = true;
  machine_structural_ordered : machine_round_ordered core;
  machine_structural_cache : machine_round_exact_caches_wf model core
}.

Theorem machine_initial_structural_wf model registers entry :
  machine_round_file_admitted registers = true ->
  machine_structural_wf model (machine_round_initial model registers entry).
Proof.
  intro Hfile; constructor.
  - apply machine_round_initial_admitted; exact Hfile.
  - apply machine_round_initial_ordered.
  - apply machine_round_initial_exact_caches_wf.
Qed.
Theorem machine_prepare_preserves_structural_wf model core prepared :
  machine_structural_wf model core ->
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_structural_wf model (machine_round_prepared_after prepared).
Proof.
  intros [Hadmit Horder Hcache] Hprepare; constructor.
  - eapply machine_prepare_round_admitted; eauto.
  - eapply machine_prepare_round_preserves_ordering; eauto.
  - eapply machine_prepare_round_exact_caches_wf; eauto.
Qed.
Theorem machine_structural_implies_representation model core :
  machine_structural_wf model core -> machine_round_representation_wf model core.
Proof. intros [Hadmit Horder Hcache]; split; [exact Hadmit|].
  apply machine_round_exact_caches_imply_age_values; exact Hcache. Qed.
Theorem machine_begin_preserves_structural_wf model core state :
  machine_structural_wf model core -> machine_begin_round model core = RoundCoreSuccess state ->
  machine_structural_wf model (machine_blocking_core state).
Proof.
  intros [Hadmit Horder Hcache] Hbegin; constructor.
  - eapply machine_begin_preserves_admitted; eauto.
  - destruct state as [after|after].
    + eapply machine_round_begin_preserves_ordering; eauto.
    + unfold machine_begin_round in Hbegin.
      destruct (machine_prepare_round model core) as [prepared|reason]; [|discriminate].
      destruct (machine_round_prepared_request prepared); inversion Hbegin; subst; exact Horder.
  - eapply machine_begin_preserves_exact_caches; eauto.
Qed.
Theorem machine_resume_preserves_structural_wf model core departure after :
  machine_structural_wf model core -> machine_resume_round model core departure = Some after ->
  machine_structural_wf model after.
Proof.
  intros [Hadmit Horder Hcache] Hresume; constructor.
  - eapply machine_resume_preserves_admitted; eauto.
  - eapply machine_round_resume_preserves_ordering; eauto.
  - eapply machine_resume_preserves_exact_caches; eauto.
Qed.
Theorem machine_transition_preserves_structural_wf model input before after :
  machine_structural_wf model (machine_blocking_core before) ->
  machine_transition model input before = RoundCoreSuccess (Some after) ->
  machine_structural_wf model (machine_blocking_core after).
Proof.
  destruct input as [departure|],before as [core|core];
    cbn [machine_transition machine_blocking_core]; intros Hwf; try discriminate.
  - destruct (machine_resume_round model core departure) as [next|] eqn:Hresume; [|discriminate].
    intro H; inversion H; subst; eapply machine_resume_preserves_structural_wf; eauto.
  - destruct (machine_begin_round model core) as [next|reason] eqn:Hbegin; [|discriminate].
    intro H; inversion H; subst; eapply machine_begin_preserves_structural_wf; eauto.
Qed.
Theorem machine_admitted_round_preserves_structural_wf model departures history core event finalHistory after :
  machine_structural_wf model core ->
  machine_admitted_round model departures history core event finalHistory after ->
  machine_structural_wf model after.
Proof.
  intros Hwf Hround.
  destruct (machine_admitted_round_executable _ _ _ _ _ _ _ Hround)
    as [Hbegin|[_ [departure [_ Hresume]]]].
  - exact (machine_begin_preserves_structural_wf _ _ _ Hwf Hbegin).
  - eapply machine_resume_preserves_structural_wf; eauto.
Qed.
Theorem machine_admitted_run_preserves_structural_wf model departures history core events finalHistory after :
  machine_structural_wf model core ->
  machine_admitted_run model departures history core events finalHistory after ->
  machine_structural_wf model after.
Proof.
  intros Hwf Hrun; revert Hwf. induction Hrun; intro Hwf; [exact Hwf|].
  apply IHHrun; eapply machine_admitted_round_preserves_structural_wf; eauto.
Qed.
Theorem machine_normalize_preserves_structural_wf model core :
  machine_structural_wf model core ->
  machine_structural_wf model
    (machine_clock_normalize (LRSemantics.lr_service_clock (round_core_service core)) core).
Proof.
  intros [Hadmit Horder Hcache]; constructor.
  - apply machine_clock_normalize_at_boundary_admitted; exact Hadmit.
  - apply machine_round_set_service_ordered; exact Horder.
  - apply machine_round_exact_caches_set_service; exact Hcache.
Qed.

Print Assumptions machine_transition_preserves_structural_wf.
Print Assumptions machine_admitted_run_preserves_structural_wf.

(* The interval's lower endpoint is an existential proof witness, never a
   machine field or a reachability premise. This strengthens the structural
   universe while leaving operand/snapshot provenance as separate obligations. *)
Record machine_owned_structural_wf model core : Prop := {
  machine_owned_structure : machine_structural_wf model core;
  machine_owned_interval : machine_round_owned core
}.

Theorem machine_initial_owned_structural_wf model registers entry :
  machine_round_file_admitted registers = true ->
  machine_owned_structural_wf model (machine_round_initial model registers entry).
Proof.
  intro Hfile; constructor.
  - apply machine_initial_structural_wf; exact Hfile.
  - apply machine_round_initial_owned.
Qed.
Theorem machine_prepare_preserves_owned_structural_wf model core prepared :
  machine_owned_structural_wf model core ->
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_owned_structural_wf model (machine_round_prepared_after prepared).
Proof.
  intros [Hstructure [retired Hinterval]] Hprepare; constructor.
  - eapply machine_prepare_preserves_structural_wf; eauto.
  - exists (retired + length (machine_round_observed_retires prepared))%nat.
    eapply machine_prepare_round_preserves_live_interval; eauto.
    exact (machine_structural_ordered _ _ Hstructure).
Qed.
Theorem machine_transition_preserves_owned_structural_wf model input before after :
  machine_owned_structural_wf model (machine_blocking_core before) ->
  machine_transition model input before = RoundCoreSuccess (Some after) ->
  machine_owned_structural_wf model (machine_blocking_core after).
Proof.
  intros [Hstructure Howned] Htransition; constructor.
  - eapply machine_transition_preserves_structural_wf; eauto.
  - eapply machine_transition_preserves_owned; eauto.
    exact (machine_structural_ordered _ _ Hstructure).
Qed.
Theorem machine_admitted_run_preserves_owned_structural_wf
    model departures history core events finalHistory after :
  machine_owned_structural_wf model core ->
  machine_admitted_run model departures history core events finalHistory after ->
  machine_owned_structural_wf model after.
Proof.
  intros [Hstructure Howned] Hrun; constructor.
  - eapply machine_admitted_run_preserves_structural_wf; eauto.
  - exact (proj2 (machine_admitted_run_preserves_owned _ _ _ _ _ _ _
      (machine_structural_ordered _ _ Hstructure) Howned Hrun)).
Qed.
Theorem machine_normalize_preserves_owned_structural_wf model core :
  machine_owned_structural_wf model core ->
  machine_owned_structural_wf model
    (machine_clock_normalize (LRSemantics.lr_service_clock (round_core_service core)) core).
Proof.
  intros [Hstructure [retired Hinterval]]; constructor.
  - apply machine_normalize_preserves_structural_wf; exact Hstructure.
  - exists retired. apply machine_round_set_service_live_interval; exact Hinterval.
Qed.

Print Assumptions machine_transition_preserves_owned_structural_wf.
Print Assumptions machine_admitted_run_preserves_owned_structural_wf.
