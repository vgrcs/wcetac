(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Contiguous live occurrence ownership. The lower endpoint is a proof-only
   retired-prefix witness; no machine field or supplied execution schedule is
   introduced. This strengthens annotation consistency independently of
   reachability and prepares the counter interpretation of PipelineObserved. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import RegisterIdentity MachineOwnership MachineInstructions
  MachineRoundCore MachineRoundFacts MachineRoundStructure MachineRoundPreservation MachineRoundOrdering MachineRoundPrefix.
Import ListNotations.
Local Open Scope nat_scope.

Definition machine_round_live core serial := exists task,
  In (RoundActive task) (machine_round_slot_list (round_core_slots core)) /\
  machine_round_task_serial task = serial.
Definition machine_round_live_interval core retired :=
  retired <= round_core_next_issue core /\ forall serial,
    machine_round_live core serial <-> retired <= serial /\ serial < round_core_next_issue core.

Lemma machine_round_live_iff_ids core serial :
  machine_round_live core serial <->
  In serial (flat_map machine_round_slot_id (machine_round_slot_list (round_core_slots core))).
Proof.
  split.
  - intros [task [Hin <-]]. apply in_flat_map. exists (RoundActive task). split; [exact Hin|now left].
  - intros Hin. apply in_flat_map in Hin as [slot [Hin Hserial]].
    destruct slot as [reuse|task]; [contradiction|].
    simpl in Hserial. exists task. intuition congruence.
Qed.

Lemma machine_round_active_serial_in slots task :
  In (RoundActive task) slots ->
  In (machine_round_task_serial task) (flat_map machine_round_slot_id slots).
Proof.
  intros Hin. apply in_flat_map. exists (RoundActive task). split; [exact Hin|now left].
Qed.

Lemma machine_round_nodup_serial_unique slots first second :
  NoDup (flat_map machine_round_slot_id slots) ->
  In (RoundActive first) slots -> In (RoundActive second) slots ->
  machine_round_task_serial first = machine_round_task_serial second -> first = second.
Proof.
  induction slots as [|slot slots IH]; [simpl; tauto|].
  destruct slot as [reuse|task]; cbn [flat_map machine_round_slot_id app]; intros Hnodup Hfirst Hsecond Hserial.
  - simpl in Hfirst,Hsecond. destruct Hfirst as [Hbad|Hfirst]; [discriminate|].
    destruct Hsecond as [Hbad|Hsecond]; [discriminate|]. eapply IH; eauto.
  - inversion Hnodup as [|? ? Hnot Htail]; subst. simpl in Hfirst,Hsecond.
    destruct Hfirst as [Efirst|Hfirst]; destruct Hsecond as [Esecond|Hsecond].
    + congruence.
    + inversion Efirst; subst. exfalso. apply Hnot.
      unfold machine_round_task_serial in Hserial. rewrite Hserial. now apply machine_round_active_serial_in.
    + inversion Esecond; subst. exfalso. apply Hnot.
      unfold machine_round_task_serial in Hserial. rewrite <- Hserial. now apply machine_round_active_serial_in.
    + eapply IH; eauto.
Qed.

Theorem machine_round_admitted_serial_unique model core first second :
  machine_round_core_admitted model core = true ->
  In (RoundActive first) (machine_round_slot_list (round_core_slots core)) ->
  In (RoundActive second) (machine_round_slot_list (round_core_slots core)) ->
  machine_round_task_serial first = machine_round_task_serial second -> first = second.
Proof.
  intros Hadmitted. eapply machine_round_nodup_serial_unique.
  apply frame_nodupb_spec. unfold machine_round_core_admitted in Hadmitted.
  rewrite !andb_true_iff in Hadmitted. tauto.
Qed.

Theorem machine_round_initial_live_interval model registers entry :
  machine_round_live_interval (machine_round_initial model registers entry) 0.
Proof.
  split; [reflexivity|]. intros serial. split.
  - intros [task [Hin _]]. simpl in Hin; intuition discriminate.
  - simpl; lia.
Qed.

Lemma machine_round_prepare_advance_at model core prepared index slot :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  nth_error (machine_round_slot_list (round_core_slots core)) index = Some slot ->
  exists output, machine_round_advance_slot model core
    (machine_round_decode_index (round_core_slots core)) index slot = RoundCoreSuccess output.
Proof.
  intros Hprepare Hslot.
  destruct (machine_prepare_round_execution _ _ _ Hprepare)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretirement Hprepared]]]]]]]]]]]].
  destruct index as [|[|[|index]]]; cbn [machine_round_slot_list nth_error] in Hslot;
    try discriminate; [| | |destruct index; discriminate];
    injection Hslot as Hslot; rewrite Hslot in Hfirst || rewrite Hslot in Hsecond || rewrite Hslot in Hthird; eauto.
Qed.

Lemma machine_round_advance_nonmem_active model core chosen index task output :
  machine_round_advance_slot model core chosen index (RoundActive task) = RoundCoreSuccess output ->
  round_core_task_phase task <> RoundMEM ->
  exists after, machine_round_output_slot output = RoundActive after /\
    round_core_task_occurrence after = round_core_task_occurrence task.
Proof.
  unfold machine_round_advance_slot.
  destruct (machine_round_instruction model (round_core_task_occurrence task)); [|discriminate].
  destruct (round_core_task_phase task);
    try destruct (machine_round_chosen chosen index && machine_round_dependencies_clear model core m);
    try destruct (machine_eval_concrete _ _ _); try discriminate;
    intros H Hphase; try contradiction; inversion H; subst; eexists; split; reflexivity.
Qed.

Theorem machine_round_nonmem_survives model core prepared task :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
  round_core_task_phase task <> RoundMEM ->
  machine_round_live (machine_round_prepared_after prepared) (machine_round_task_serial task).
Proof.
  intros Hprepare Hin Hphase. apply In_nth_error in Hin as [index Hslot].
  destruct (machine_round_prepare_advance_at _ _ _ _ _ Hprepare Hslot) as [output Hadvance].
  destruct (machine_round_advance_nonmem_active _ _ _ _ _ _ Hadvance Hphase) as [after [Hafter Ho]].
  pose proof (machine_round_active_advance_visible _ _ _ _ _ _ Hprepare Hslot Hadvance) as Hvisible.
  rewrite Hafter in Hvisible. exists after. split; [eapply nth_error_In; exact Hvisible|].
  unfold machine_round_task_serial; now rewrite Ho.
Qed.

Lemma machine_round_issue_active model core issue occurrence :
  machine_round_prepare_issue model core = RoundCoreSuccess issue ->
  machine_round_issue_occurrence issue = Some occurrence ->
  exists task, machine_round_issue_slot issue = RoundActive task /\
    round_core_task_occurrence task = occurrence.
Proof.
  unfold machine_round_prepare_issue.
  destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))));
    [|discriminate].
  destruct (round_core_model_image model (round_core_fetch_pc core));
    [destruct (machine_round_instruction model (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)));
      [|discriminate]|]; intros H; inversion H; subst; simpl; intros Hocc; try discriminate.
  inversion Hocc; subst. eexists; split; reflexivity.
Qed.

Theorem machine_round_fresh_survives model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  round_core_next_issue (machine_round_prepared_after prepared) = S (round_core_next_issue core) ->
  machine_round_live (machine_round_prepared_after prepared) (round_core_next_issue core).
Proof.
  intros Hprepare Hnext.
  destruct (machine_prepare_round_execution _ _ _ Hprepare)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretirement Hprepared]]]]]]]]]]]].
  rewrite Hprepared in Hnext.
  cbn [machine_round_publish_preparation machine_round_prepared_after round_core_next_issue] in Hnext.
  destruct (machine_round_issue_occurrence issue) as [occurrence|] eqn:Hfresh; [|lia].
  destruct chosen as [index|]; [|inversion Hissue; subst; discriminate].
  destruct (machine_round_issue_active _ _ _ _ Hissue Hfresh) as [task [Hslot Hocc]].
  destruct (machine_round_issue_fresh _ _ _ _ Hissue Hfresh) as [Hidentity _].
  exists task. split.
  - assert (Hreuse : machine_round_reuse_index (round_core_slots core) = Some index) by auto.
    destruct (machine_round_reuse_selects_reusable _ _ Hreuse) as [reuse HreuseSlot].
    rewrite Hprepared. cbn [machine_round_publish_preparation machine_round_prepared_after round_core_slots
      machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2].
    destruct index as [|[|[|index]]]; cbn [machine_round_slot_list nth_error] in HreuseSlot;
      try discriminate; [| | |destruct index; discriminate];
      cbn [machine_round_chosen Nat.eqb]; rewrite Hslot; simpl; auto.
  - unfold machine_round_task_serial. rewrite Hocc,Hidentity; reflexivity.
Qed.

Theorem machine_round_retire_interval_first model core prepared retired occurrence :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_ordered core -> machine_round_live_interval core retired ->
  In occurrence (machine_round_observed_retires prepared) -> occurrence_number occurrence = retired.
Proof.
  intros Hp Ho [Hbound Hinterval] Hretire.
  destruct (proj1 (machine_round_observed_retire_source _ _ _ _ Hp) Hretire) as [task [Hin [Hmem Eocc]]].
  assert (Hlive : machine_round_live core (occurrence_number occurrence)).
  { exists task. split; [exact Hin|unfold machine_round_task_serial; now rewrite Eocc]. }
  apply Hinterval in Hlive as [Hlower Hupper].
  assert (Hfirst : machine_round_live core retired) by (apply Hinterval; lia).
  destruct Hfirst as [first [Ifirst Efirst]].
  pose proof (machine_round_observed_retire_oldest _ _ _ _ _ Hp Ho Hretire Ifirst) as Hle.
  rewrite Efirst in Hle; lia.
Qed.

Theorem machine_round_retire_interval_word model core prepared retired :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_ordered core -> machine_round_live_interval core retired ->
  machine_round_observed_retires prepared = [] \/
  exists occurrence, machine_round_observed_retires prepared = [occurrence] /\
    occurrence_number occurrence = retired /\ retired < round_core_next_issue core.
Proof.
  intros Hp Ho Hinterval.
  pose proof (machine_round_observed_retires_at_most_one _ _ _ Hp) as Hlength.
  destruct (machine_round_observed_retires prepared) as [|occurrence rest] eqn:Hword; [auto|].
  destruct rest; [|simpl in Hlength; lia]. right. exists occurrence; split; [reflexivity|].
  assert (Hin : In occurrence (machine_round_observed_retires prepared)) by (rewrite Hword; now left).
  pose proof (machine_round_retire_interval_first _ _ _ _ _ Hp Ho Hinterval Hin) as E.
  split; [exact E|].
  apply (machine_round_observed_retire_source _ _ _ _ Hp) in Hin as [task [Hin [_ Hocc]]].
  destruct Hinterval as [_ Hinterval].
  assert (Hlive : machine_round_live core retired).
  { exists task; split; [exact Hin|unfold machine_round_task_serial; now rewrite <- Hocc,E]. }
  now apply Hinterval in Hlive as [_ Hupper].
Qed.

Lemma machine_round_admitted_live_bound model core serial :
  machine_round_core_admitted model core = true -> machine_round_live core serial ->
  serial < round_core_next_issue core.
Proof.
  intros Hadmitted [task [Hin <-]].
  pose proof (machine_round_admitted_slots _ _ Hadmitted) as Hslots.
  apply forallb_forall with (x:=RoundActive task) in Hslots; [|exact Hin].
  exact (proj2 (machine_round_task_admitted_pc _ _ _ Hslots)).
Qed.

Lemma machine_round_survivor_source model core task :
  machine_round_survivor model core task ->
  exists before, In (RoundActive before) (machine_round_slot_list (round_core_slots core)) /\
    machine_round_task_serial task = machine_round_task_serial before /\
    round_core_task_phase before <> RoundMEM.
Proof.
  intros [index [before [output [Hslot [Hadvance Hafter]]]]].
  destruct (machine_round_advance_active_shape _ _ _ _ _ _ _ Hadvance Hafter) as [Ho Hp].
  exists before. split; [eapply nth_error_In; exact Hslot|]. split.
  - unfold machine_round_task_serial; now rewrite Ho.
  - intros Hmem; now rewrite Hmem in Hp.
Qed.

Lemma machine_round_after_live_lower model core prepared retired serial :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_ordered core -> machine_round_live_interval core retired ->
  machine_round_live (machine_round_prepared_after prepared) serial ->
  retired + length (machine_round_observed_retires prepared) <= serial.
Proof.
  intros Hp Ho Hinterval [task [Hin Eserial]].
  destruct (machine_prepare_round_inputs _ _ _ Hp) as [_ [Hadmitted _]].
  destruct (machine_round_retire_interval_word _ _ _ _ Hp Ho Hinterval)
    as [Hempty|[occurrence [Hword [Eocc Hretired]]]].
  - rewrite Hempty; simpl.
    destruct (machine_prepare_round_active_origin _ _ _ _ Hp Hin) as [Hsurvive|[Hfresh _]].
    + destruct (machine_round_survivor_source _ _ _ Hsurvive) as [before [Ibefore [Esame Hnonmem]]].
      assert (Hlive : machine_round_live core serial).
      { exists before. split; [exact Ibefore|lia]. }
      apply (proj2 Hinterval) in Hlive; lia.
    + destruct Hinterval as [Hretired _]. lia.
  - rewrite Hword; simpl.
    destruct (machine_prepare_round_active_origin _ _ _ _ Hp Hin) as [Hsurvive|[Hfresh _]]; [|lia].
    destruct (machine_round_survivor_source _ _ _ Hsurvive) as [before [Ibefore [Esame Hnonmem]]].
    assert (Hlive : machine_round_live core serial).
    { exists before. split; [exact Ibefore|lia]. }
    apply (proj2 Hinterval) in Hlive as [Hlower Hupper].
    assert (Hneq : serial <> retired).
    { intros E. assert (Hretire : In occurrence (machine_round_observed_retires prepared))
        by (rewrite Hword; now left).
      apply (machine_round_observed_retire_source _ _ _ _ Hp) in Hretire
        as [old [Iold [Pold Oold]]].
      assert (Hsame : machine_round_task_serial before = machine_round_task_serial old).
      { unfold machine_round_task_serial in *. rewrite <- Oold. lia. }
      pose proof (machine_round_admitted_serial_unique _ _ _ _ Hadmitted Ibefore Iold Hsame) as Ebefore.
      subst before; contradiction. }
    lia.
Qed.

Lemma machine_round_after_live_complete model core prepared retired serial :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_ordered core -> machine_round_live_interval core retired ->
  retired + length (machine_round_observed_retires prepared) <= serial ->
  serial < round_core_next_issue (machine_round_prepared_after prepared) ->
  machine_round_live (machine_round_prepared_after prepared) serial.
Proof.
  intros Hp Ho Hinterval Hlower Hupper.
  destruct (Nat.lt_ge_cases serial (round_core_next_issue core)) as [Hold|Hfresh].
  - assert (Hlive : machine_round_live core serial) by (apply (proj2 Hinterval); lia).
    destruct Hlive as [task [Hin Eserial]].
    assert (Hnonmem : round_core_task_phase task <> RoundMEM).
    { intros Hmem.
      assert (Hretire : In (round_core_task_occurrence task) (machine_round_observed_retires prepared)).
      { apply (machine_round_observed_retire_source _ _ _ _ Hp). exists task; auto. }
      pose proof (machine_round_retire_interval_first _ _ _ _ _ Hp Ho Hinterval Hretire) as Efirst.
      destruct (machine_round_retire_interval_word _ _ _ _ Hp Ho Hinterval)
        as [Hempty|[occurrence [Hword [Eocc Hretired]]]].
      - rewrite Hempty in Hretire; contradiction.
      - rewrite Hword in Hlower. simpl in Hlower. unfold machine_round_task_serial in Eserial; lia. }
    rewrite <- Eserial. eapply machine_round_nonmem_survives; eauto.
  - destruct (machine_prepare_round_issue_counter _ _ _ Hp) as [Hsame|Hnext]; [lia|].
    assert (E : serial = round_core_next_issue core) by lia. subst serial.
    eapply machine_round_fresh_survives; eauto.
Qed.

Theorem machine_prepare_round_preserves_live_interval model core prepared retired :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_ordered core -> machine_round_live_interval core retired ->
  machine_round_live_interval (machine_round_prepared_after prepared)
    (retired + length (machine_round_observed_retires prepared)).
Proof.
  intros Hp Ho Hinterval. split.
  - pose proof (machine_prepare_round_issue_counter _ _ _ Hp) as Hnext.
    destruct (machine_round_retire_interval_word _ _ _ _ Hp Ho Hinterval)
      as [Hempty|[occurrence [Hword [Eocc Hretired]]]].
    + rewrite Hempty; simpl. destruct Hinterval as [Hretired _]. lia.
    + rewrite Hword; simpl; lia.
  - intros serial. split.
    + intros Hlive. split.
      * eapply machine_round_after_live_lower; eauto.
      * eapply machine_round_admitted_live_bound; [eapply machine_prepare_round_admitted; exact Hp|exact Hlive].
    + intros [Hlower Hupper]. eapply machine_round_after_live_complete; eauto.
Qed.

Theorem machine_round_set_service_live_interval core service retired :
  machine_round_live_interval (machine_round_set_service core service) retired <->
  machine_round_live_interval core retired.
Proof. reflexivity. Qed.

Print Assumptions machine_round_admitted_serial_unique.
Print Assumptions machine_round_fresh_survives.
Print Assumptions machine_round_retire_interval_first.
Print Assumptions machine_prepare_round_preserves_live_interval.
