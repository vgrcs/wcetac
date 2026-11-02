(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Exact finite-capacity concrete LRU shape for global and saved caches.
   This strengthens the older age/value predicate without imposing exact
   shape on abstract must caches or requiring snapshots to be reachable.
   Snapshot provenance is a separate semantic invariant. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import RegisterIdentity CacheLRU CacheRepresentation MachineRoundCore MachineRoundFacts
  MachineRoundCache MachineBlocking MachineBlockingSoundness MachineBlockingPreservation.
Import ListNotations.

Definition machine_round_exact_cache_wf model cache :=
  @cache_exact_representation Z Z (round_core_model_capacity model) (fun address : Z => address) cache.
Definition machine_round_slot_exact_cache_wf model slot := match slot with
| RoundReusable _ => True
| RoundActive task => machine_round_exact_cache_wf model (round_core_task_cache task) end.
Definition machine_round_exact_caches_wf model core :=
  machine_round_exact_cache_wf model (round_core_cache core) /\
  Forall (machine_round_slot_exact_cache_wf model) (machine_round_slot_list (round_core_slots core)).

Theorem machine_round_initial_exact_caches_wf model registers entry :
  machine_round_exact_caches_wf model (machine_round_initial model registers entry).
Proof.
  split; [apply cache_exact_empty|].
  repeat constructor.
Qed.

Theorem machine_round_exact_caches_set_service model core service :
  machine_round_exact_caches_wf model (machine_round_set_service core service) <->
  machine_round_exact_caches_wf model core.
Proof. reflexivity. Qed.

Theorem machine_round_advance_exact_cache_wf model core chosen index slot output :
  machine_round_slot_exact_cache_wf model slot ->
  machine_round_advance_slot model core chosen index slot = RoundCoreSuccess output ->
  machine_round_slot_exact_cache_wf model (machine_round_output_slot output).
Proof.
  intros Hcache Hadvance. destruct slot as [reuse|task].
  - cbn [machine_round_advance_slot] in Hadvance. inversion Hadvance; subst; exact I.
  - destruct (machine_round_output_slot output) as [reuse|after] eqn:Hafter; [exact I|].
    destruct (machine_round_advance_keeps_occurrence _ _ _ _ _ _ _ Hadvance Hafter)
      as [_ [_ Hsnapshot]]. unfold machine_round_slot_exact_cache_wf. rewrite Hsnapshot; exact Hcache.
Qed.

Theorem machine_round_issue_exact_caches_wf model core issue :
  machine_round_exact_cache_wf model (round_core_cache core) ->
  machine_round_prepare_issue model core = RoundCoreSuccess issue ->
  machine_round_exact_cache_wf model (machine_round_issue_cache issue) /\
  machine_round_slot_exact_cache_wf model (machine_round_issue_slot issue).
Proof.
  intros Hcache. unfold machine_round_prepare_issue.
  destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))));
    [|discriminate].
  destruct (round_core_model_image model (round_core_fetch_pc core));
    [|intros H; inversion H; subst; split; [exact Hcache|exact I]].
  destruct (machine_round_instruction model (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)));
    [|discriminate].
  intros H; inversion H; subst. split; apply cache_exact_access_preserves; exact Hcache.
Qed.

Lemma machine_round_replace_exact_cache_wf model chosen index issue output :
  machine_round_slot_exact_cache_wf model (machine_round_issue_slot issue) ->
  machine_round_slot_exact_cache_wf model (machine_round_output_slot output) ->
  machine_round_slot_exact_cache_wf model
    (if machine_round_chosen chosen index then machine_round_issue_slot issue
     else machine_round_output_slot output).
Proof. intros Hi Ho; destruct (machine_round_chosen chosen index); assumption. Qed.

Theorem machine_prepare_round_exact_caches_wf model core prepared :
  machine_round_exact_caches_wf model core ->
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_exact_caches_wf model (machine_round_prepared_after prepared).
Proof.
  intros [Hcache Hslots] Hprepare.
  destruct (machine_prepare_round_execution _ _ _ Hprepare)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretirement Hprepared]]]]]]]]]]]].
  assert (HissueCaches : machine_round_exact_cache_wf model (machine_round_issue_cache issue) /\
      machine_round_slot_exact_cache_wf model (machine_round_issue_slot issue)).
  { destruct chosen.
    - eapply machine_round_issue_exact_caches_wf; eauto.
    - inversion Hissue; subst; split; [exact Hcache|exact I]. }
  destruct HissueCaches as [HissuedCache HissuedSlot].
  unfold machine_round_slot_list in Hslots.
  inversion Hslots as [|slot0 rest0 Hslot0 Hrest0]; subst.
  inversion Hrest0 as [|slot1 rest1 Hslot1 Hrest1]; subst.
  inversion Hrest1 as [|slot2 rest2 Hslot2 Hrest2]; subst.
  split; [exact HissuedCache|].
  cbn [machine_round_publish_preparation machine_round_prepared_after round_core_slots
    machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2].
  constructor.
  - apply machine_round_replace_exact_cache_wf; [exact HissuedSlot|].
    exact (machine_round_advance_exact_cache_wf _ _ _ _ _ _ Hslot0 Hfirst).
  - constructor.
    + apply machine_round_replace_exact_cache_wf; [exact HissuedSlot|].
      exact (machine_round_advance_exact_cache_wf _ _ _ _ _ _ Hslot1 Hsecond).
    + constructor; [|constructor].
      apply machine_round_replace_exact_cache_wf; [exact HissuedSlot|].
      exact (machine_round_advance_exact_cache_wf _ _ _ _ _ _ Hslot2 Hthird).
Qed.

Print Assumptions machine_round_initial_exact_caches_wf.
Print Assumptions machine_prepare_round_exact_caches_wf.

Theorem machine_round_exact_cache_implies_age_values model cache :
  machine_round_exact_cache_wf model cache -> machine_round_cache_wf model cache.
Proof. exact (fun H=>proj1 H). Qed.

Theorem machine_round_exact_caches_imply_age_values model core :
  machine_round_exact_caches_wf model core -> machine_round_caches_wf model core.
Proof.
  intros [Hcache Hslots]; split; [exact(proj1 Hcache)|].
  apply Forall_impl with (P:=machine_round_slot_exact_cache_wf model); [|exact Hslots].
  intros [reuse|task] H; [exact I|exact(proj1 H)].
Qed.

Theorem machine_begin_preserves_exact_caches model core state :
  machine_round_exact_caches_wf model core ->
  machine_begin_round model core=RoundCoreSuccess state ->
  machine_round_exact_caches_wf model (machine_blocking_core state).
Proof.
  intros Hcache; unfold machine_begin_round.
  destruct(machine_prepare_round model core) as [prepared|reason] eqn:Hprepare; [|discriminate].
  destruct(machine_round_prepared_request prepared) as [request|].
  - intros H; inversion H; subst state; exact Hcache.
  - intros H; inversion H; subst state; cbn [machine_blocking_core].
    apply machine_round_exact_caches_set_service.
    eapply machine_prepare_round_exact_caches_wf; eauto.
Qed.

Theorem machine_resume_preserves_exact_caches model core departure after :
  machine_round_exact_caches_wf model core ->
  machine_resume_round model core departure=Some after ->
  machine_round_exact_caches_wf model after.
Proof.
  intros Hcache Hresume.
  destruct(machine_resume_derived _ _ _ _ Hresume)
    as [prepared[request[Hprepare[Hrequest[Hid[Htime->]]]]]].
  apply machine_round_exact_caches_set_service.
  eapply machine_prepare_round_exact_caches_wf; eauto.
Qed.

Theorem machine_transition_preserves_exact_caches model input before after :
  machine_round_exact_caches_wf model (machine_blocking_core before) ->
  machine_transition model input before=RoundCoreSuccess(Some after) ->
  machine_round_exact_caches_wf model (machine_blocking_core after).
Proof.
  destruct input as [departure|],before as [core|core];
    cbn [machine_transition machine_blocking_core]; intros Hcache; try discriminate.
  - destruct(machine_resume_round model core departure) as [next|] eqn:Hresume; [|discriminate].
    intros H; inversion H; subst after; eapply machine_resume_preserves_exact_caches; eauto.
  - destruct(machine_begin_round model core) as [next|reason] eqn:Hbegin; [|discriminate].
    intros H; inversion H; subst after; eapply machine_begin_preserves_exact_caches; eauto.
Qed.

Theorem machine_admitted_round_preserves_exact_caches
    model departures history core event final_history after :
  machine_round_exact_caches_wf model core ->
  machine_admitted_round model departures history core event final_history after ->
  machine_round_exact_caches_wf model after.
Proof.
  intros Hcache Hround.
  destruct(machine_admitted_round_executable _ _ _ _ _ _ _ Hround)
    as [Hbegin|[_[departure[_ Hresume]]]].
  - exact(machine_begin_preserves_exact_caches _ _ _ Hcache Hbegin).
  - eapply machine_resume_preserves_exact_caches; eauto.
Qed.

Theorem machine_admitted_run_preserves_exact_caches
    model departures history core events final_history after :
  machine_round_exact_caches_wf model core ->
  machine_admitted_run model departures history core events final_history after ->
  machine_round_exact_caches_wf model after.
Proof.
  intros Hcache Hrun; revert Hcache. induction Hrun; intros Hcache; [exact Hcache|].
  apply IHHrun; eapply machine_admitted_round_preserves_exact_caches; eauto.
Qed.

Theorem machine_initial_run_exact_caches model departures registers entry events history after :
  machine_admitted_run model departures [] (machine_round_initial model registers entry)
    events history after -> machine_round_exact_caches_wf model after.
Proof.
  intros Hrun; eapply machine_admitted_run_preserves_exact_caches;
    eauto using machine_round_initial_exact_caches_wf.
Qed.

Print Assumptions machine_transition_preserves_exact_caches.
Print Assumptions machine_admitted_run_preserves_exact_caches.
Print Assumptions machine_initial_run_exact_caches.
