(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Proof-only saved-cache ownership for actual ordinary machine preparations.
   A ghost table is updated from generated fetch/retirement observations; it
   is not a runtime field, certificate premise or supplied compatible schedule.
   Local consistency applies to arbitrary states; initial execution gives the
   causal claim that every live snapshot is its own fetch's post-access cache. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity CacheLRU LRFetchSnapshots
  MachineOwnership MachineInstructions MachineRoundCore MachineRoundFacts
  MachineRoundStructure MachineRoundTotality MachineRankedRuns MachineRoundOrdering MachineRoundPrefix MachineBlocking.
Import ListNotations.
Local Open Scope nat_scope.

Definition machine_snapshot_table := nat -> option machine_round_cache.
Definition machine_snapshot_owned core (saved : machine_snapshot_table) : Prop :=
  (forall task, In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
    saved (machine_round_task_serial task) = Some (round_core_task_cache task)) /\
  (forall serial cache, saved serial = Some cache -> exists task,
    In (RoundActive task) (machine_round_slot_list (round_core_slots core)) /\
    machine_round_task_serial task = serial).
Definition machine_snapshot_empty : machine_snapshot_table := fun _ => None.
Definition machine_snapshot_retiredb prepared serial :=
  existsb (fun occurrence => Nat.eqb serial (occurrence_number occurrence))
    (machine_round_observed_retires prepared).
Definition machine_snapshot_issued prepared (saved : machine_snapshot_table) : machine_snapshot_table :=
  match machine_round_prepared_fetch prepared with
  | Some (occurrence,_) => lr_snapshot_write Nat.eq_dec saved (occurrence_number occurrence)
      (Some (round_core_cache (machine_round_prepared_after prepared)))
  | None => saved end.
Definition machine_snapshot_after prepared (saved : machine_snapshot_table) : machine_snapshot_table :=
  fun serial => if machine_snapshot_retiredb prepared serial then None
    else machine_snapshot_issued prepared saved serial.

Lemma machine_snapshot_live_key slots task :
  In (RoundActive task) slots ->
  In (machine_round_task_serial task) (flat_map machine_round_slot_id slots).
Proof. intros Hin. apply in_flat_map. exists (RoundActive task). split; [exact Hin|now left]. Qed.

Lemma machine_snapshot_unique_key slots first second :
  NoDup (flat_map machine_round_slot_id slots) ->
  In (RoundActive first) slots -> In (RoundActive second) slots ->
  machine_round_task_serial first = machine_round_task_serial second -> first=second.
Proof.
  induction slots as [|slot slots IH]; simpl; [tauto|].
  destruct slot as [reuse|task]; cbn [machine_round_slot_id app].
  - intros Hunique [Hbad|Hfirst] [Hbad'|Hsecond] Heq; try discriminate; eauto.
  - intros Hunique Hfirst Hsecond Heq. inversion Hunique as [|key keys Hfresh Htail]; subst.
    destruct Hfirst as [Hfirst|Hfirst]; destruct Hsecond as [Hsecond|Hsecond].
    + congruence.
    + inversion Hfirst; subst first. exfalso. apply Hfresh. change (In (machine_round_task_serial task) (flat_map machine_round_slot_id slots)).
      rewrite Heq. eapply machine_snapshot_live_key; exact Hsecond.
    + inversion Hsecond; subst second. exfalso. apply Hfresh. change (In (machine_round_task_serial task) (flat_map machine_round_slot_id slots)).
      rewrite <- Heq. eapply machine_snapshot_live_key; exact Hfirst.
    + eapply IH; eauto.
Qed.

Lemma machine_snapshot_core_unique model core first second :
  machine_round_core_admitted model core=true ->
  In (RoundActive first) (machine_round_slot_list (round_core_slots core)) ->
  In (RoundActive second) (machine_round_slot_list (round_core_slots core)) ->
  machine_round_task_serial first=machine_round_task_serial second -> first=second.
Proof.
  intro Hadmit. eapply machine_snapshot_unique_key.
  apply frame_nodupb_spec. unfold machine_round_core_admitted in Hadmit.
  rewrite !andb_true_iff in Hadmit; tauto.
Qed.

Lemma machine_snapshot_live_bounded model core task :
  machine_round_core_admitted model core=true ->
  In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
  machine_round_task_serial task < round_core_next_issue core.
Proof.
  intros Hadmit Hin. pose proof (machine_round_admitted_slots _ _ Hadmit) as Hslots.
  apply forallb_forall with (x:=RoundActive task) in Hslots; [|exact Hin].
  exact (proj2 (machine_round_task_admitted_pc _ _ _ Hslots)).
Qed.

Theorem machine_snapshot_initial model registers entry :
  machine_snapshot_owned (machine_round_initial model registers entry) machine_snapshot_empty.
Proof. split; [intros task Hin; simpl in Hin; intuition discriminate|intros serial cache H; discriminate]. Qed.

Theorem machine_snapshot_set_service core service saved :
  machine_snapshot_owned (machine_round_set_service core service) saved <-> machine_snapshot_owned core saved.
Proof. reflexivity. Qed.

Lemma machine_snapshot_retiredb_spec model core prepared serial :
  machine_prepare_round model core=RoundCoreSuccess prepared ->
  machine_snapshot_retiredb prepared serial=true <->
  exists task, In (RoundActive task) (machine_round_slot_list (round_core_slots core)) /\
    round_core_task_phase task=RoundMEM /\ serial=machine_round_task_serial task.
Proof.
  intro Hprepare. unfold machine_snapshot_retiredb. rewrite existsb_exists. split.
  - intros [occurrence [Hin Heq]]. apply Nat.eqb_eq in Heq.
    apply (machine_round_observed_retire_source _ _ _ _ Hprepare) in Hin.
    destruct Hin as [task [Hin [Hphase ->]]]. exists task; auto.
  - intros [task [Hin [Hphase ->]]]. exists (round_core_task_occurrence task). split.
    + apply (machine_round_observed_retire_source _ _ _ _ Hprepare). exists task; auto.
    + apply Nat.eqb_refl.
Qed.

Lemma machine_snapshot_retiredb_fresh model core prepared :
  machine_prepare_round model core=RoundCoreSuccess prepared ->
  machine_snapshot_retiredb prepared (round_core_next_issue core)=false.
Proof.
  intros Hprepare. destruct (machine_prepare_round_inputs _ _ _ Hprepare) as [_ [Hadmit _]].
  destruct (machine_snapshot_retiredb prepared (round_core_next_issue core)) eqn:Hretired; [|reflexivity].
  apply (machine_snapshot_retiredb_spec _ _ _ _ Hprepare) in Hretired as [task [Hin [_ Heq]]].
  pose proof (machine_snapshot_live_bounded _ _ _ Hadmit Hin); lia.
Qed.

Lemma machine_snapshot_survivor_origin model core task :
  machine_round_survivor model core task -> exists before,
    In (RoundActive before) (machine_round_slot_list (round_core_slots core)) /\
    round_core_task_phase before<>RoundMEM /\
    round_core_task_occurrence task=round_core_task_occurrence before /\
    round_core_task_cache task=round_core_task_cache before.
Proof.
  intros [index [before [output [Hslot [Hadvance Hafter]]]]].
  destruct (machine_round_advance_keeps_occurrence _ _ _ _ _ _ _ Hadvance Hafter) as [Hocc [_ Hcache]].
  destruct (machine_round_advance_active_shape _ _ _ _ _ _ _ Hadvance Hafter) as [_ Hphase].
  exists before. split; [eapply nth_error_In; exact Hslot|]. split.
  - intros Hmem; rewrite Hmem in Hphase; exact Hphase.
  - auto.
Qed.

Lemma machine_snapshot_survivor_not_retired model core prepared task :
  machine_prepare_round model core=RoundCoreSuccess prepared ->
  machine_round_survivor model core task ->
  machine_snapshot_retiredb prepared (machine_round_task_serial task)=false.
Proof.
  intros Hprepare Hsurvivor.
  destruct (machine_snapshot_survivor_origin _ _ _ Hsurvivor) as [before [Hin [Hphase [Hocc Hcache]]]].
  destruct (machine_prepare_round_inputs _ _ _ Hprepare) as [_ [Hadmit _]].
  destruct (machine_snapshot_retiredb prepared (machine_round_task_serial task)) eqn:Hretired; [|reflexivity].
  apply (machine_snapshot_retiredb_spec _ _ _ _ Hprepare) in Hretired as [retired [Hr [Hp Heq]]].
  assert (before=retired).
  { eapply machine_snapshot_core_unique; eauto. unfold machine_round_task_serial in *; congruence. }
  subst; contradiction.
Qed.

Lemma machine_snapshot_issue_description model core issue :
  machine_round_prepare_issue model core=RoundCoreSuccess issue ->
  match machine_round_issue_occurrence issue with
  | None => machine_round_issue_slot issue=RoundReusable RoundReady
  | Some occurrence => exists task, machine_round_issue_slot issue=RoundActive task /\
      round_core_task_occurrence task=occurrence /\
      machine_round_task_serial task=round_core_next_issue core /\
      round_core_task_cache task=machine_round_issue_cache issue end.
Proof.
  unfold machine_round_prepare_issue.
  destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))));
    [|discriminate].
  destruct (round_core_model_image model (round_core_fetch_pc core)).
  - destruct (machine_round_instruction model (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)));
      [|discriminate]. intros H; inversion H; subst. eexists; repeat split; reflexivity.
  - intros H; inversion H; reflexivity.
Qed.

Lemma machine_snapshot_retirement_valid model core first second third retirement :
  machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
    0 (round_core_slot0 (round_core_slots core))=RoundCoreSuccess first ->
  machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
    1 (round_core_slot1 (round_core_slots core))=RoundCoreSuccess second ->
  machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
    2 (round_core_slot2 (round_core_slots core))=RoundCoreSuccess third ->
  machine_round_retirements first second third=(match retirement with None=>[]|Some r=>[r] end) ->
  match retirement with None=>True|Some r=>machine_round_retirement_event (machine_round_retired_event r) end.
Proof.
  intros Hfirst Hsecond Hthird Hretirement.
  assert (Hall : Forall (fun retired=>machine_round_retirement_event (machine_round_retired_event retired))
    (machine_round_retirements first second third)).
  { unfold machine_round_retirements. rewrite !Forall_app. repeat split.
    - destruct (machine_round_output_retirement first) as [r|] eqn:Hr; constructor.
      + exact (machine_round_advance_retirement_valid _ _ _ _ _ _ Hfirst r Hr).
      + constructor.
    - destruct (machine_round_output_retirement second) as [r|] eqn:Hr; constructor.
      + exact (machine_round_advance_retirement_valid _ _ _ _ _ _ Hsecond r Hr).
      + constructor.
    - destruct (machine_round_output_retirement third) as [r|] eqn:Hr; constructor.
      + exact (machine_round_advance_retirement_valid _ _ _ _ _ _ Hthird r Hr).
      + constructor. }
  rewrite Hretirement in Hall. destruct retirement; [inversion Hall; assumption|exact I].
Qed.

Lemma machine_snapshot_publication_fetch model core chosen issue first second third retirement :
  (match retirement with None=>True|Some r=>machine_round_retirement_event (machine_round_retired_event r) end) ->
  machine_round_prepared_fetch (machine_round_publish_preparation model core chosen issue first second third retirement)=
  option_map (fun occurrence=>(occurrence,machine_round_issue_hit issue)) (machine_round_issue_occurrence issue).
Proof.
  unfold machine_round_prepared_fetch,machine_round_publish_preparation; simpl.
  destruct (machine_round_issue_occurrence issue); [reflexivity|].
  destruct retirement as [[registers event]|]; [|reflexivity].
  destruct event; simpl; [contradiction|reflexivity].
Qed.

Theorem machine_snapshot_prepare_active_origin model core prepared task :
  machine_prepare_round model core=RoundCoreSuccess prepared ->
  In (RoundActive task) (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) ->
  machine_round_survivor model core task \/
  (exists hit, machine_round_prepared_fetch prepared=Some (round_core_task_occurrence task,hit) /\
    machine_round_task_serial task=round_core_next_issue core /\
    round_core_task_cache task=round_core_cache (machine_round_prepared_after prepared)).
Proof.
  intros Hprepare Hin.
  destruct (machine_prepare_round_execution _ _ _ Hprepare)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretirement Hprepared]]]]]]]]]]]].
  rewrite Hprepared in Hin.
  destruct (machine_round_publication_active_origin _ _ _ _ _ _ _ _ _ Hin) as [Hold|Hfresh].
  - left. simpl in Hold. destruct Hold as [E|[E|[E|Hfalse]]]; [| | |contradiction].
    + eapply machine_round_advance_survivor with (index:=0); [reflexivity|exact Hfirst|exact E].
    + eapply machine_round_advance_survivor with (index:=1); [reflexivity|exact Hsecond|exact E].
    + eapply machine_round_advance_survivor with (index:=2); [reflexivity|exact Hthird|exact E].
  - right. assert (Hvalid:=machine_snapshot_retirement_valid _ _ _ _ _ _ Hfirst Hsecond Hthird Hretirement).
    destruct chosen as [index|]; [|inversion Hissue; subst issue; discriminate].
    pose proof (machine_snapshot_issue_description _ _ _ Hissue) as Hdesc.
    destruct (machine_round_issue_occurrence issue) as [occurrence|] eqn:Hocc; [|congruence].
    destruct Hdesc as [issued [Hslot [Hidentity [Hserial Hcache]]]]. rewrite Hfresh in Hslot.
    inversion Hslot; subst issued. exists (machine_round_issue_hit issue). rewrite Hprepared.
    split; [rewrite machine_snapshot_publication_fetch by exact Hvalid; rewrite Hocc,Hidentity; reflexivity|].
    split; [exact Hserial|exact Hcache].
Qed.

Lemma machine_snapshot_publication_issued model core index issue first second third retirement task :
  index<3 -> machine_round_issue_slot issue=RoundActive task ->
  In (RoundActive task) (machine_round_slot_list (round_core_slots (machine_round_prepared_after
    (machine_round_publish_preparation model core (Some index) issue first second third retirement)))).
Proof.
  intros Hindex Hslot. destruct index as [|[|[|index]]]; try lia;
    cbn [machine_round_publish_preparation machine_round_prepared_after round_core_slots machine_round_slot_list
      round_core_slot0 round_core_slot1 round_core_slot2 machine_round_chosen Nat.eqb];
    rewrite Hslot; simpl; auto.
Qed.

Theorem machine_snapshot_fetched_live model core prepared occurrence hit :
  machine_prepare_round model core=RoundCoreSuccess prepared ->
  machine_round_prepared_fetch prepared=Some (occurrence,hit) ->
  occurrence_number occurrence=round_core_next_issue core /\
  exists task, In (RoundActive task) (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) /\
    round_core_task_occurrence task=occurrence /\
    round_core_task_cache task=round_core_cache (machine_round_prepared_after prepared).
Proof.
  intros Hprepare Hfetch.
  destruct (machine_prepare_round_execution _ _ _ Hprepare)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretirement Hprepared]]]]]]]]]]]].
  assert (Hvalid:=machine_snapshot_retirement_valid _ _ _ _ _ _ Hfirst Hsecond Hthird Hretirement).
  rewrite Hprepared,machine_snapshot_publication_fetch in Hfetch by exact Hvalid.
  destruct chosen as [index|]; [|inversion Hissue; subst issue; discriminate].
  pose proof (machine_snapshot_issue_description _ _ _ Hissue) as Hdesc.
  destruct (machine_round_issue_occurrence issue) as [fresh|] eqn:Hocc; [|discriminate].
  inversion Hfetch; subst fresh hit.
  destruct Hdesc as [task [Hslot [Hidentity [Hserial Hcache]]]].
  split; [unfold machine_round_task_serial in Hserial; now rewrite Hidentity in Hserial|].
  exists task. split.
  - rewrite Hprepared. apply machine_snapshot_publication_issued; [|exact Hslot].
    destruct (machine_round_reuse_selects_reusable _ _ (eq_sym Hchosen)) as [reuse Hindex].
    assert (Hbound : index<length (machine_round_slot_list (round_core_slots core))).
    { apply nth_error_Some. rewrite Hindex; discriminate. }
    rewrite machine_round_slots_three in Hbound; exact Hbound.
  - split; [exact Hidentity|rewrite Hprepared; exact Hcache].
Qed.

Lemma machine_snapshot_advance_nonmem model core chosen index before output :
  round_core_task_phase before<>RoundMEM ->
  machine_round_advance_slot model core chosen index (RoundActive before)=RoundCoreSuccess output ->
  exists after, machine_round_output_slot output=RoundActive after.
Proof.
  intros Hphase. unfold machine_round_advance_slot.
  destruct (machine_round_instruction model (round_core_task_occurrence before)); [|discriminate].
  destruct (round_core_task_phase before) eqn:Hp; [| | |contradiction].
  - intros H; inversion H; eexists; reflexivity.
  - destruct (machine_round_chosen chosen index && machine_round_dependencies_clear model core m);
      intros H; inversion H; eexists; reflexivity.
  - destruct (machine_eval_concrete _ _ _); [|discriminate].
    intros H; inversion H; eexists; reflexivity.
Qed.

Theorem machine_snapshot_nonmem_survives model core prepared before :
  machine_prepare_round model core=RoundCoreSuccess prepared ->
  In (RoundActive before) (machine_round_slot_list (round_core_slots core)) ->
  round_core_task_phase before<>RoundMEM ->
  exists after, In (RoundActive after)
    (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) /\
    round_core_task_occurrence after=round_core_task_occurrence before /\
    round_core_task_cache after=round_core_task_cache before.
Proof.
  intros Hprepare Hin Hphase.
  destruct (machine_prepare_round_inputs _ _ _ Hprepare) as [_ [Hadmit _]].
  pose proof (machine_round_admitted_slots _ _ Hadmit) as Hslots.
  apply forallb_forall with (x:=RoundActive before) in Hslots; [|exact Hin].
  destruct (In_nth_error _ _ Hin) as [index Hindex].
  destruct (machine_round_advance_total model core (machine_round_decode_index (round_core_slots core))
    index (RoundActive before) Hslots) as [output Hadvance].
  destruct (machine_snapshot_advance_nonmem _ _ _ _ _ _ Hphase Hadvance) as [after Hafter].
  pose proof (machine_round_active_advance_visible _ _ _ _ _ _ Hprepare Hindex Hadvance) as Hvisible.
  rewrite Hafter in Hvisible. exists after. split; [eapply nth_error_In; exact Hvisible|].
  destruct (machine_round_advance_keeps_occurrence _ _ _ _ _ _ _ Hadvance Hafter) as [Hocc [_ Hcache]]. auto.
Qed.

Lemma machine_snapshot_issued_old model core prepared saved serial :
  machine_prepare_round model core=RoundCoreSuccess prepared -> serial<round_core_next_issue core ->
  machine_snapshot_issued prepared saved serial=saved serial.
Proof.
  intros Hprepare Hserial. unfold machine_snapshot_issued.
  destruct (machine_round_prepared_fetch prepared) as [[occurrence hit]|] eqn:Hfetch; [|reflexivity].
  destruct (machine_snapshot_fetched_live _ _ _ _ _ Hprepare Hfetch) as [Hfresh _].
  apply lr_snapshot_write_other; lia.
Qed.

Theorem machine_prepare_snapshot_ownership model core prepared saved :
  machine_prepare_round model core=RoundCoreSuccess prepared ->
  machine_snapshot_owned core saved ->
  machine_snapshot_owned (machine_round_prepared_after prepared) (machine_snapshot_after prepared saved).
Proof.
  intros Hprepare [Hlookup Hsupport].
  destruct (machine_prepare_round_inputs _ _ _ Hprepare) as [_ [Hadmit _]]. split.
  - intros task Hin. unfold machine_snapshot_after.
    destruct (machine_snapshot_prepare_active_origin _ _ _ _ Hprepare Hin) as [Hsurvivor|Hfresh].
    + rewrite (machine_snapshot_survivor_not_retired _ _ _ _ Hprepare Hsurvivor).
      destruct (machine_round_survivor_age_phase _ _ _ Hadmit Hsurvivor) as [Hage _].
      rewrite (machine_snapshot_issued_old _ _ _ _ _ Hprepare Hage).
      destruct (machine_snapshot_survivor_origin _ _ _ Hsurvivor) as [before [Hbefore [_ [Hocc Hcache]]]].
      unfold machine_round_task_serial. rewrite Hocc,Hcache. apply Hlookup; exact Hbefore.
    + destruct Hfresh as [hit [Hfetch [Hserial Hcache]]].
      rewrite Hserial,(machine_snapshot_retiredb_fresh _ _ _ Hprepare).
      unfold machine_snapshot_issued. rewrite Hfetch.
      replace (round_core_next_issue core) with (occurrence_number (round_core_task_occurrence task))
        by exact Hserial.
      rewrite lr_snapshot_write_same,Hcache; reflexivity.
  - intros serial cache Hpresent. unfold machine_snapshot_after in Hpresent.
    destruct (machine_snapshot_retiredb prepared serial) eqn:Hretired; [discriminate|].
    assert (Hold : saved serial=Some cache -> exists task,
      In (RoundActive task) (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) /\
      machine_round_task_serial task=serial).
    { intros Hsaved. destruct (Hsupport _ _ Hsaved) as [before [Hin Hserial]].
      assert (Hnonmem : round_core_task_phase before<>RoundMEM).
      { intros Hmem. assert (Hretired' : machine_snapshot_retiredb prepared serial=true).
        { apply (machine_snapshot_retiredb_spec _ _ _ _ Hprepare). exists before; auto. }
        congruence. }
      destruct (machine_snapshot_nonmem_survives _ _ _ _ Hprepare Hin Hnonmem)
        as [task [Htask [Hocc _]]]. exists task. split; [exact Htask|].
      unfold machine_round_task_serial in *; congruence. }
    unfold machine_snapshot_issued in Hpresent.
    destruct (machine_round_prepared_fetch prepared) as [[occurrence hit]|] eqn:Hfetch.
    + unfold lr_snapshot_write in Hpresent. destruct (Nat.eq_dec serial (occurrence_number occurrence)) as [Heq|Hneq].
      * destruct (machine_snapshot_fetched_live _ _ _ _ _ Hprepare Hfetch)
          as [_ [task [Hin [Hocc _]]]]. exists task; split; [exact Hin|].
        unfold machine_round_task_serial; congruence.
      * apply Hold; exact Hpresent.
    + apply Hold; exact Hpresent.
Qed.

Definition machine_snapshot_event_valid (saved : machine_snapshot_table) event : Prop :=
  match event with
  | RoundFetchObservation _ _=>True
  | RoundRetireObservation occurrence _ cache=>saved (occurrence_number occurrence)=Some cache end.

Lemma machine_snapshot_advance_retirement model core chosen index slot output saved :
  (match slot with RoundReusable _=>True |RoundActive task=>
    saved (machine_round_task_serial task)=Some (round_core_task_cache task) end) ->
  machine_round_advance_slot model core chosen index slot=RoundCoreSuccess output ->
  forall retired, machine_round_output_retirement output=Some retired ->
    machine_snapshot_event_valid saved (machine_round_retired_event retired).
Proof.
  intros Hsaved. destruct slot as [reuse|task]; cbn [machine_round_advance_slot].
  - intros H; inversion H; subst; intros retired Hretired; discriminate.
  - destruct (machine_round_instruction model (round_core_task_occurrence task)); [|discriminate].
    destruct (round_core_task_phase task).
    + intros H; inversion H; subst; intros retired Hretired; discriminate.
    + destruct (machine_round_chosen chosen index && machine_round_dependencies_clear model core m);
        intros H; inversion H; subst; intros retired Hretired; discriminate.
    + destruct (machine_eval_concrete _ _ _); [|discriminate].
      intros H; inversion H; subst; intros retired Hretired; discriminate.
    + intros H; inversion H; subst; intros retired Hretired.
      inversion Hretired; subst retired; exact Hsaved.
Qed.

Theorem machine_snapshot_prepared_events_owned model core prepared saved :
  machine_prepare_round model core=RoundCoreSuccess prepared -> machine_snapshot_owned core saved ->
  Forall (machine_snapshot_event_valid saved) (machine_round_prepared_events prepared).
Proof.
  intros Hprepare [Hlookup Hsupport].
  assert (Hslot : forall slot, In slot (machine_round_slot_list (round_core_slots core)) ->
    match slot with RoundReusable _=>True |RoundActive task=>saved (machine_round_task_serial task)=Some (round_core_task_cache task) end).
  { intros [reuse|task] Hin; [exact I|apply Hlookup; exact Hin]. }
  destruct (machine_prepare_round_execution _ _ _ Hprepare)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretirement Hprepared]]]]]]]]]]]].
  assert (Hall : Forall (fun retired=>machine_snapshot_event_valid saved (machine_round_retired_event retired))
    (machine_round_retirements first second third)).
  { unfold machine_round_retirements. rewrite !Forall_app. repeat split.
    - destruct (machine_round_output_retirement first) as [r|] eqn:Hr; constructor; [|constructor].
      eapply (machine_snapshot_advance_retirement _ _ _ _ _ _ saved); [apply Hslot; now left|exact Hfirst|exact Hr].
    - destruct (machine_round_output_retirement second) as [r|] eqn:Hr; constructor; [|constructor].
      eapply (machine_snapshot_advance_retirement _ _ _ _ _ _ saved); [apply Hslot; right; now left|exact Hsecond|exact Hr].
    - destruct (machine_round_output_retirement third) as [r|] eqn:Hr; constructor; [|constructor].
      eapply (machine_snapshot_advance_retirement _ _ _ _ _ _ saved); [apply Hslot; right; right; now left|exact Hthird|exact Hr]. }
  rewrite Hretirement in Hall. rewrite Hprepared.
  cbn [machine_round_publish_preparation machine_round_prepared_events]. apply Forall_app. split.
  - destruct (machine_round_issue_occurrence issue); repeat constructor.
  - destruct retirement; [inversion Hall; subst; constructor; [assumption|constructor]|constructor].
Qed.

Theorem machine_snapshot_retirement_lookup model core prepared saved occurrence pc cache :
  machine_prepare_round model core=RoundCoreSuccess prepared -> machine_snapshot_owned core saved ->
  In (RoundRetireObservation occurrence pc cache) (machine_round_prepared_events prepared) ->
  saved (occurrence_number occurrence)=Some cache.
Proof.
  intros Hprepare Howned Hin. pose proof (machine_snapshot_prepared_events_owned _ _ _ _ Hprepare Howned) as Hall.
  apply Forall_forall with (x:=RoundRetireObservation occurrence pc cache) in Hall; assumption.
Qed.

Theorem machine_snapshot_retirement_removes model core prepared saved occurrence pc cache :
  machine_prepare_round model core=RoundCoreSuccess prepared ->
  In (RoundRetireObservation occurrence pc cache) (machine_round_prepared_events prepared) ->
  machine_snapshot_after prepared saved (occurrence_number occurrence)=None.
Proof.
  intros Hprepare Hin. unfold machine_snapshot_after.
  assert (Hretired : machine_snapshot_retiredb prepared (occurrence_number occurrence)=true).
  { unfold machine_snapshot_retiredb. apply existsb_exists. exists occurrence; split; [|apply Nat.eqb_refl].
    unfold machine_round_observed_retires. apply in_flat_map.
    exists (RoundRetireObservation occurrence pc cache); split; [exact Hin|now left]. }
  rewrite Hretired; reflexivity.
Qed.

Theorem machine_snapshot_fetch_records_access model core prepared saved occurrence hit :
  machine_prepare_round model core=RoundCoreSuccess prepared ->
  machine_round_prepared_fetch prepared=Some (occurrence,hit) ->
  machine_snapshot_after prepared saved (occurrence_number occurrence)=
    Some (cache_concrete_access Z.eq_dec (round_core_model_capacity model) (fun address : Z=>address)
      (round_core_cache core) (occurrence_address occurrence)).
Proof.
  intros Hprepare Hfetch.
  destruct (machine_snapshot_fetched_live _ _ _ _ _ Hprepare Hfetch) as [Hfresh _].
  unfold machine_snapshot_after. rewrite Hfresh,(machine_snapshot_retiredb_fresh _ _ _ Hprepare).
  unfold machine_snapshot_issued. rewrite Hfetch,<-Hfresh,lr_snapshot_write_same.
  destruct (machine_prepare_cache_view _ _ _ Hprepare) as [suffix [Hretirement [Hlength Hview]]].
  rewrite Hfetch in Hview. destruct Hview as [_ [_ [Hcache _]]]. now rewrite Hcache.
Qed.

Definition machine_snapshot_public_update model (input : option LRPendingEvents.lr_departure_event) before saved :=
  match before,input with
  | MachineBoundary core,None => match machine_prepare_round model core with
      | RoundCoreUnknown _=>saved
      | RoundCoreSuccess prepared=>match machine_round_prepared_request prepared with
          | Some _=>saved |None=>machine_snapshot_after prepared saved end end
  | MachineAwait core,Some _=>match machine_prepare_round model core with
      | RoundCoreUnknown _=>saved |RoundCoreSuccess prepared=>machine_snapshot_after prepared saved end
  | _,_=>saved end.
Definition machine_snapshot_blocking_core state := match state with
  | MachineBoundary core|MachineAwait core=>core end.

Theorem machine_begin_snapshot_ownership model core after saved :
  machine_snapshot_owned core saved -> machine_begin_round model core=RoundCoreSuccess after ->
  machine_snapshot_owned (machine_snapshot_blocking_core after)
    (machine_snapshot_public_update model None (MachineBoundary core) saved).
Proof.
  intros Howned. unfold machine_begin_round,machine_snapshot_public_update.
  destruct (machine_prepare_round model core) as [prepared|reason] eqn:Hprepare; [|discriminate].
  destruct (machine_round_prepared_request prepared); intro H; inversion H; subst after.
  - exact Howned.
  - apply machine_snapshot_set_service. eapply machine_prepare_snapshot_ownership; eauto.
Qed.

Theorem machine_resume_snapshot_ownership model core departure after saved :
  machine_snapshot_owned core saved -> machine_resume_round model core departure=Some after ->
  machine_snapshot_owned after
    (machine_snapshot_public_update model (Some departure) (MachineAwait core) saved).
Proof.
  intros Howned Hresume. unfold machine_snapshot_public_update.
  destruct (machine_resume_derived _ _ _ _ Hresume)
    as [prepared [request [Hprepare [_ [_ [_ Hafter]]]]]].
  rewrite Hprepare,Hafter. apply machine_snapshot_set_service.
  eapply machine_prepare_snapshot_ownership; eauto.
Qed.

Theorem machine_transition_snapshot_ownership model input before after saved :
  machine_snapshot_owned (machine_snapshot_blocking_core before) saved ->
  machine_transition model input before=RoundCoreSuccess (Some after) ->
  machine_snapshot_owned (machine_snapshot_blocking_core after)
    (machine_snapshot_public_update model input before saved).
Proof.
  destruct before as [core|core]; destruct input as [departure|];
    cbn [machine_transition machine_snapshot_blocking_core]; intros Howned Htransition; try discriminate.
  - destruct (machine_begin_round model core) as [next|reason] eqn:Hbegin; [|discriminate].
    inversion Htransition; subst after. eapply machine_begin_snapshot_ownership; eauto.
  - destruct (machine_resume_round model core departure) as [next|] eqn:Hresume; [|discriminate].
    inversion Htransition; subst after. eapply machine_resume_snapshot_ownership; eauto.
Qed.

(* The proof history follows every actual successful public transition.
   Entering Await retains the old table; publication occurs only on completion.
   Polling/nontransitions are not execution steps. No service assumption is
   needed for this representation invariant, which does not assert timing. *)
Inductive machine_snapshot_execution model : machine_blocking_state -> machine_snapshot_table ->
  list (option LRPendingEvents.lr_departure_event) -> machine_blocking_state -> machine_snapshot_table -> Prop :=
| MachineSnapshotExecutionNil state saved : machine_snapshot_execution model state saved [] state saved
| MachineSnapshotExecutionStep before saved input middle inputs after final :
    machine_transition model input before=RoundCoreSuccess (Some middle) ->
    machine_snapshot_execution model middle (machine_snapshot_public_update model input before saved) inputs after final ->
    machine_snapshot_execution model before saved (input::inputs) after final.

Theorem machine_snapshot_execution_preserves model before saved inputs after final :
  machine_snapshot_execution model before saved inputs after final ->
  machine_snapshot_owned (machine_snapshot_blocking_core before) saved ->
  machine_snapshot_owned (machine_snapshot_blocking_core after) final.
Proof.
  intros Hrun. induction Hrun; intros Howned; [exact Howned|].
  apply IHHrun. eapply machine_transition_snapshot_ownership; eauto.
Qed.

Theorem machine_initial_execution_snapshot_provenance model registers entry inputs after final :
  machine_snapshot_execution model (MachineBoundary (machine_round_initial model registers entry))
    machine_snapshot_empty inputs after final ->
  machine_snapshot_owned (machine_snapshot_blocking_core after) final.
Proof. intros Hrun. eapply machine_snapshot_execution_preserves; [exact Hrun|apply machine_snapshot_initial]. Qed.

Theorem machine_snapshot_execution_covers_public_path model before inputs after :
  machine_ranked_path (fun state input next=>
    machine_transition model input state=RoundCoreSuccess (Some next)) before inputs after ->
  forall saved, exists final, machine_snapshot_execution model before saved inputs after final.
Proof.
  intros Hpath. induction Hpath; intro saved.
  - exists saved; constructor.
  - destruct (IHHpath (machine_snapshot_public_update model event before saved)) as [final Hfinal].
    exists final; econstructor; eauto.
Qed.

Theorem machine_actual_initial_path_has_snapshot_provenance model registers entry inputs after :
  machine_ranked_path (fun state input next=>
    machine_transition model input state=RoundCoreSuccess (Some next))
    (MachineBoundary (machine_round_initial model registers entry)) inputs after ->
  exists final,
    machine_snapshot_execution model (MachineBoundary (machine_round_initial model registers entry))
      machine_snapshot_empty inputs after final /\
    machine_snapshot_owned (machine_snapshot_blocking_core after) final.
Proof.
  intros Hpath. destruct (machine_snapshot_execution_covers_public_path _ _ _ _ Hpath machine_snapshot_empty)
    as [final Hrun]. exists final; split; [exact Hrun|].
  eapply machine_initial_execution_snapshot_provenance; exact Hrun.
Qed.

Print Assumptions machine_prepare_snapshot_ownership.
Print Assumptions machine_snapshot_retirement_lookup.
Print Assumptions machine_snapshot_fetch_records_access.
Print Assumptions machine_initial_execution_snapshot_provenance.

Print Assumptions machine_actual_initial_path_has_snapshot_provenance.
