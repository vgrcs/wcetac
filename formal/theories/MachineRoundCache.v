(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Preservation of the existing cache age/value admission for the common
   ordinary core and every active saved snapshot. This is representation
   consistency, not an assumption that every admitted snapshot is reachable
   or belongs to a particular past access. No producer history is required. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import RegisterIdentity CacheLRU MachineRoundCore MachineRoundFacts.
Import ListNotations.

Definition machine_round_cache_wf model cache :=
  @cache_admitted Z Z (round_core_model_capacity model) (fun address : Z => address) cache.
Definition machine_round_slot_cache_wf model slot := match slot with
| RoundReusable _ => True
| RoundActive task => machine_round_cache_wf model (round_core_task_cache task) end.
Definition machine_round_caches_wf model core :=
  machine_round_cache_wf model (round_core_cache core) /\
  Forall (machine_round_slot_cache_wf model) (machine_round_slot_list (round_core_slots core)).

Theorem machine_round_initial_caches_wf model registers entry :
  machine_round_caches_wf model (machine_round_initial model registers entry).
Proof.
  split; [intros address age value H; discriminate|].
  repeat constructor.
Qed.

Theorem machine_round_caches_set_service model core service :
  machine_round_caches_wf model (machine_round_set_service core service) <->
  machine_round_caches_wf model core.
Proof. reflexivity. Qed.

Theorem machine_round_advance_cache_wf model core chosen index slot output :
  machine_round_slot_cache_wf model slot ->
  machine_round_advance_slot model core chosen index slot = RoundCoreSuccess output ->
  machine_round_slot_cache_wf model (machine_round_output_slot output).
Proof.
  intros Hcache Hadvance. destruct slot as [reuse|task].
  - cbn [machine_round_advance_slot] in Hadvance. inversion Hadvance; subst; exact I.
  - destruct (machine_round_output_slot output) as [reuse|after] eqn:Hafter; [exact I|].
    destruct (machine_round_advance_keeps_occurrence _ _ _ _ _ _ _ Hadvance Hafter)
      as [_ [_ Hsnapshot]]. unfold machine_round_slot_cache_wf. rewrite Hsnapshot; exact Hcache.
Qed.

Theorem machine_round_issue_caches_wf model core issue :
  machine_round_cache_wf model (round_core_cache core) ->
  machine_round_prepare_issue model core = RoundCoreSuccess issue ->
  machine_round_cache_wf model (machine_round_issue_cache issue) /\
  machine_round_slot_cache_wf model (machine_round_issue_slot issue).
Proof.
  intros Hcache. unfold machine_round_prepare_issue.
  destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))));
    [|discriminate].
  destruct (round_core_model_image model (round_core_fetch_pc core));
    [|intros H; inversion H; subst; split; [exact Hcache|exact I]].
  destruct (machine_round_instruction model (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)));
    [|discriminate].
  intros H; inversion H; subst. split; apply cache_concrete_access_admitted; exact Hcache.
Qed.

Lemma machine_round_replace_cache_wf model chosen index issue output :
  machine_round_slot_cache_wf model (machine_round_issue_slot issue) ->
  machine_round_slot_cache_wf model (machine_round_output_slot output) ->
  machine_round_slot_cache_wf model
    (if machine_round_chosen chosen index then machine_round_issue_slot issue
     else machine_round_output_slot output).
Proof. intros Hi Ho; destruct (machine_round_chosen chosen index); assumption. Qed.

Theorem machine_prepare_round_caches_wf model core prepared :
  machine_round_caches_wf model core ->
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_caches_wf model (machine_round_prepared_after prepared).
Proof.
  intros [Hcache Hslots] Hprepare.
  destruct (machine_prepare_round_execution _ _ _ Hprepare)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretirement Hprepared]]]]]]]]]]]].
  assert (HissueCaches : machine_round_cache_wf model (machine_round_issue_cache issue) /\
      machine_round_slot_cache_wf model (machine_round_issue_slot issue)).
  { destruct chosen.
    - eapply machine_round_issue_caches_wf; eauto.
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
  - apply machine_round_replace_cache_wf; [exact HissuedSlot|].
    exact (machine_round_advance_cache_wf _ _ _ _ _ _ Hslot0 Hfirst).
  - constructor.
    + apply machine_round_replace_cache_wf; [exact HissuedSlot|].
      exact (machine_round_advance_cache_wf _ _ _ _ _ _ Hslot1 Hsecond).
    + constructor; [|constructor].
      apply machine_round_replace_cache_wf; [exact HissuedSlot|].
      exact (machine_round_advance_cache_wf _ _ _ _ _ _ Hslot2 Hthird).
Qed.

Print Assumptions machine_round_initial_caches_wf.
Print Assumptions machine_prepare_round_caches_wf.
