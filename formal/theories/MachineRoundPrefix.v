(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Causal observations of successful ordinary-machine preparations. Decode is read
   from actual arbitration and dependency guards; retirement is read from
   actual emitted events. Neither observation invents a future completion.
   This is the local bridge toward PipelineObserved, not yet its complete
   counter/phase realization: contiguous ownership and round-indexed phase
   correspondence remain separate obligations. The final public adapters
   identify publication only at a completed boundary; entering Await does not
   publish these prepared observations. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore
  MachineRoundFacts MachineRoundStructure MachineRoundOrdering MachineBlocking.
Import ListNotations.
Local Open Scope nat_scope.

Definition machine_round_decoding model core :=
  match machine_round_decode_index (round_core_slots core) with
  | None => None
  | Some index => match nth_error (machine_round_slot_list (round_core_slots core)) index with
    | Some (RoundActive task) => match round_core_task_phase task with
      | RoundDI => match machine_round_instruction model (round_core_task_occurrence task) with
        | Some instruction => if machine_round_dependencies_clear model core instruction then Some task else None
        | None => None end
      | _ => None end
    | _ => None end end.

Theorem machine_round_decoding_spec model core task :
  machine_round_decoding model core = Some task <->
  exists index instruction,
    machine_round_decode_index (round_core_slots core) = Some index /\
    nth_error (machine_round_slot_list (round_core_slots core)) index = Some (RoundActive task) /\
    round_core_task_phase task = RoundDI /\
    machine_round_instruction model (round_core_task_occurrence task) = Some instruction /\
    machine_round_dependencies_clear model core instruction = true.
Proof.
  unfold machine_round_decoding. split.
  - destruct (machine_round_decode_index (round_core_slots core)) as [index|] eqn:Hindex; [|discriminate].
    destruct (nth_error (machine_round_slot_list (round_core_slots core)) index) as [[reuse|selected]|] eqn:Hslot;
      try discriminate.
    destruct (round_core_task_phase selected) eqn:Hphase; try discriminate.
    destruct (machine_round_instruction model (round_core_task_occurrence selected)) as [instruction|] eqn:Hi;
      [|discriminate].
    destruct (machine_round_dependencies_clear model core instruction) eqn:Hclear; [|discriminate].
    intros H; inversion H; subst. exists index,instruction. auto.
  - intros [index [instruction [Hindex [Hslot [Hphase [Hi Hclear]]]]]].
    now rewrite Hindex,Hslot,Hphase,Hi,Hclear.
Qed.

Theorem machine_round_decoding_advance model core task :
  machine_round_decoding model core = Some task ->
  exists index,
    nth_error (machine_round_slot_list (round_core_slots core)) index = Some (RoundActive task) /\
    machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core)) index
      (RoundActive task) = RoundCoreSuccess
      (MachineRoundSlotOutput (RoundActive (machine_round_task_decoded core task)) None).
Proof.
  intros H. apply machine_round_decoding_spec in H as [index [instruction [Hindex [Hslot [Hp [Hi Hclear]]]]]].
  exists index. split; [exact Hslot|]. unfold machine_round_advance_slot.
  rewrite Hi,Hp,Hindex. cbn [machine_round_chosen]. now rewrite Nat.eqb_refl,Hclear.
Qed.

Theorem machine_round_active_advance_visible model core prepared index before output :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  nth_error (machine_round_slot_list (round_core_slots core)) index = Some (RoundActive before) ->
  machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core)) index
    (RoundActive before) = RoundCoreSuccess output ->
  nth_error (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) index =
    Some (machine_round_output_slot output).
Proof.
  intros Hprepare Hslot Hadvance.
  pose proof (machine_round_reuse_never_selects_active _ _ _ Hslot) as Hreuse.
  destruct (machine_prepare_round_execution _ _ _ Hprepare)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretirement Hprepared]]]]]]]]]]]].
  subst chosen. rewrite Hprepared.
  destruct index as [|[|[|index]]]; cbn [machine_round_slot_list nth_error] in Hslot;
    try discriminate; [| | |destruct index; discriminate].
  - injection Hslot as Hslot. rewrite Hslot in Hfirst. rewrite Hadvance in Hfirst.
    inversion Hfirst; subst. cbn [machine_round_publish_preparation machine_round_prepared_after
      round_core_slots machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2 nth_error].
    now rewrite Hreuse.
  - injection Hslot as Hslot. rewrite Hslot in Hsecond. rewrite Hadvance in Hsecond.
    inversion Hsecond; subst. cbn [machine_round_publish_preparation machine_round_prepared_after
      round_core_slots machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2 nth_error].
    now rewrite Hreuse.
  - injection Hslot as Hslot. rewrite Hslot in Hthird. rewrite Hadvance in Hthird.
    inversion Hthird; subst. cbn [machine_round_publish_preparation machine_round_prepared_after
      round_core_slots machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2 nth_error].
    now rewrite Hreuse.
Qed.

Theorem machine_round_observed_decode_published model core prepared task :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_decoding model core = Some task ->
  exists index,
    nth_error (machine_round_slot_list (round_core_slots core)) index = Some (RoundActive task) /\
    nth_error (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) index =
      Some (RoundActive (machine_round_task_decoded core task)).
Proof.
  intros Hp Hd. destruct (machine_round_decoding_advance _ _ _ Hd) as [index [Hslot Hadvance]].
  exists index. split; [exact Hslot|].
  exact (machine_round_active_advance_visible _ _ _ _ _ _ Hp Hslot Hadvance).
Qed.

Theorem machine_round_observed_decode_older_pending model core selected older :
  machine_round_ordered core -> machine_round_decoding model core = Some selected ->
  In (RoundActive older) (machine_round_slot_list (round_core_slots core)) ->
  machine_round_task_serial older < machine_round_task_serial selected ->
  round_core_task_phase older = RoundEX \/ round_core_task_phase older = RoundMEM.
Proof.
  intros Ho Hd Hin Hage.
  apply machine_round_decoding_spec in Hd as [index [instruction [Hi [Hs [Hp _]]]]].
  eapply machine_round_selected_decode_older_pending; eauto.
  unfold machine_round_chosen. rewrite Hi. apply Nat.eqb_refl.
Qed.

Definition machine_round_slot_retired slot := match slot with
| RoundActive task => match round_core_task_phase task with
  | RoundMEM => [round_core_task_occurrence task] | _ => [] end
| _ => [] end.
Definition machine_round_event_retired event := match event with
| RoundRetireObservation occurrence _ _ => [occurrence] | _ => [] end.
Definition machine_round_observed_retires prepared :=
  flat_map machine_round_event_retired (machine_round_prepared_events prepared).
Definition machine_round_output_retired output :=
  match machine_round_output_retirement output with
  | Some retired => machine_round_event_retired (machine_round_retired_event retired)
  | None => [] end.

Lemma machine_round_advance_retired_observation model core chosen index slot output :
  machine_round_advance_slot model core chosen index slot = RoundCoreSuccess output ->
  machine_round_output_retired output = machine_round_slot_retired slot.
Proof.
  destruct slot as [reuse|task]; [intros H; inversion H; reflexivity|].
  unfold machine_round_advance_slot.
  destruct (machine_round_instruction model (round_core_task_occurrence task)); [|discriminate].
  destruct (round_core_task_phase task) eqn:Hp;
    try destruct (machine_round_chosen chosen index && machine_round_dependencies_clear model core m);
    try destruct (machine_eval_concrete _ _ _); try discriminate;
    intros H; inversion H; subst; cbn [machine_round_output_retired machine_round_output_retirement
      machine_round_retired_event machine_round_event_retired machine_round_slot_retired];
    rewrite Hp; reflexivity.
Qed.

Theorem machine_round_observed_retires_exact model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_observed_retires prepared =
    flat_map machine_round_slot_retired (machine_round_slot_list (round_core_slots core)).
Proof.
  intros Hprepare.
  destruct (machine_prepare_round_execution _ _ _ Hprepare)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretirement Hprepared]]]]]]]]]]]].
  pose proof (machine_round_advance_retired_observation _ _ _ _ _ _ Hfirst) as Efirst.
  pose proof (machine_round_advance_retired_observation _ _ _ _ _ _ Hsecond) as Esecond.
  pose proof (machine_round_advance_retired_observation _ _ _ _ _ _ Hthird) as Ethird.
  rewrite Hprepared. unfold machine_round_observed_retires.
  cbn [machine_round_publish_preparation machine_round_prepared_events].
  rewrite flat_map_app. destruct (machine_round_issue_occurrence issue); cbn [flat_map machine_round_event_retired app].
  all: cbn [machine_round_slot_list flat_map]; rewrite <- Efirst,<- Esecond,<- Ethird;
    unfold machine_round_output_retired;
    unfold machine_round_retirements in Hretirement;
    destruct (machine_round_output_retirement first);
    destruct (machine_round_output_retirement second);
    destruct (machine_round_output_retirement third);
    destruct retirement; simpl in Hretirement; try discriminate;
    inversion Hretirement; subst; simpl; now rewrite ?app_nil_r.
Qed.

Theorem machine_round_observed_retire_source model core prepared occurrence :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  In occurrence (machine_round_observed_retires prepared) <->
  exists task, In (RoundActive task) (machine_round_slot_list (round_core_slots core)) /\
    round_core_task_phase task = RoundMEM /\ occurrence = round_core_task_occurrence task.
Proof.
  intros Hprepare. rewrite (machine_round_observed_retires_exact _ _ _ Hprepare),in_flat_map.
  split.
  - intros [slot [Hin Hretire]]. destruct slot as [reuse|task]; [contradiction|].
    unfold machine_round_slot_retired in Hretire. destruct (round_core_task_phase task) eqn:Hp;
      try contradiction. simpl in Hretire. exists task; intuition congruence.
  - intros [task [Hin [Hp ->]]]. exists (RoundActive task). split; [exact Hin|].
    unfold machine_round_slot_retired. rewrite Hp. now left.
Qed.

Theorem machine_round_observed_retire_oldest model core prepared occurrence other :
  machine_prepare_round model core = RoundCoreSuccess prepared -> machine_round_ordered core ->
  In occurrence (machine_round_observed_retires prepared) ->
  In (RoundActive other) (machine_round_slot_list (round_core_slots core)) ->
  occurrence_number occurrence <= machine_round_task_serial other.
Proof.
  intros Hprepare Hordered Hretired Hother.
  apply (machine_round_observed_retire_source _ _ _ _ Hprepare) in Hretired as [task [Hin [Hp ->]]].
  destruct (machine_prepare_round_inputs _ _ _ Hprepare) as [_ [Hadmitted _]].
  eapply machine_round_mem_is_oldest; eauto.
Qed.

Theorem machine_round_observed_retires_at_most_one model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  length (machine_round_observed_retires prepared) <= 1.
Proof.
  intros Hprepare. rewrite (machine_round_observed_retires_exact _ _ _ Hprepare).
  destruct (machine_prepare_round_inputs _ _ _ Hprepare) as [_ [Hadmitted _]].
  assert (Hcount : length (filter (machine_round_is_phase RoundMEM)
    (machine_round_slot_list (round_core_slots core))) <= 1).
  { apply Nat.leb_le. unfold machine_round_core_admitted in Hadmitted.
    rewrite !andb_true_iff in Hadmitted; tauto. }
  generalize Hcount. generalize (machine_round_slot_list (round_core_slots core)).
  intros slots. induction slots as [|slot slots IH]; [simpl; lia|].
  assert (E : length (flat_map machine_round_slot_retired slots) =
    length (filter (machine_round_is_phase RoundMEM) slots)).
  { clear IH. induction slots as [|item rest IHrest]; [reflexivity|].
    destruct item as [reuse|task]; simpl; [exact IHrest|].
    destruct (round_core_task_phase task); simpl; auto. }
  destruct slot as [reuse|task]; simpl; rewrite ?E; [auto|].
  destruct (round_core_task_phase task); simpl; rewrite ?E; auto.
Qed.

Theorem machine_round_begin_completed_preparation model core after :
  machine_begin_round model core = RoundCoreSuccess (MachineBoundary after) ->
  exists prepared service,
    machine_prepare_round model core = RoundCoreSuccess prepared /\
    after = machine_round_set_service (machine_round_prepared_after prepared) service.
Proof.
  unfold machine_begin_round.
  destruct (machine_prepare_round model core) as [prepared|reason] eqn:Hprepare; [|discriminate].
  destruct (machine_round_prepared_request prepared); [discriminate|].
  intros H; inversion H; subst. eauto.
Qed.

Theorem machine_round_resume_completed_preparation model core departure after :
  machine_resume_round model core departure = Some after ->
  exists prepared service,
    machine_prepare_round model core = RoundCoreSuccess prepared /\
    after = machine_round_set_service (machine_round_prepared_after prepared) service.
Proof.
  unfold machine_resume_round.
  destruct (machine_prepare_round model core) as [prepared|reason] eqn:Hprepare; [|discriminate].
  unfold machine_resume_prepared.
  destruct (machine_round_prepared_request prepared); [|discriminate].
  destruct (_ && _); [|discriminate]. intros H; inversion H; subst. eauto.
Qed.

Theorem machine_round_completed_decode_published model core prepared service task :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_decoding model core = Some task ->
  exists index, nth_error (machine_round_slot_list (round_core_slots
    (machine_round_set_service (machine_round_prepared_after prepared) service))) index =
      Some (RoundActive (machine_round_task_decoded core task)).
Proof.
  intros Hp Hd. destruct (machine_round_observed_decode_published _ _ _ _ Hp Hd)
    as [index [_ Hafter]]. exists index; exact Hafter.
Qed.

Theorem machine_round_begin_preserves_ordering model core after :
  machine_round_ordered core ->
  machine_begin_round model core = RoundCoreSuccess (MachineBoundary after) ->
  machine_round_ordered after.
Proof.
  intros Hordered Hbegin.
  destruct (machine_round_begin_completed_preparation _ _ _ Hbegin) as [prepared [service [Hp ->]]].
  apply machine_round_set_service_ordered. eapply machine_prepare_round_preserves_ordering; eauto.
Qed.

Theorem machine_round_resume_preserves_ordering model core departure after :
  machine_round_ordered core -> machine_resume_round model core departure = Some after ->
  machine_round_ordered after.
Proof.
  intros Hordered Hresume.
  destruct (machine_round_resume_completed_preparation _ _ _ _ Hresume) as [prepared [service [Hp ->]]].
  apply machine_round_set_service_ordered. eapply machine_prepare_round_preserves_ordering; eauto.
Qed.

Print Assumptions machine_round_decoding_spec.
Print Assumptions machine_round_active_advance_visible.
Print Assumptions machine_round_observed_decode_published.
Print Assumptions machine_round_observed_retires_exact.
Print Assumptions machine_round_observed_retire_oldest.
Print Assumptions machine_round_begin_preserves_ordering.
Print Assumptions machine_round_resume_preserves_ordering.
