(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Every successful ordinary preparation projects to the executable residual
   scheduler. Immutable source instructions determine reservations; the source
   image and incoming cache determine the offered fetch before capacity is
   checked. Physical slot placement is forgotten only up to permutation.

   Finite admitted runs and public begin/resume prefixes derive their complete
   issue/decode/retirement observations. Entry can be any admitted source-aligned
   inventory, with no fabricated past schedule or future completion. Begin
   alone publishes no logical round. The proof-only actual_trace forgets the
   LR service state, but its existence is derived from actual admitted runs.
   These results cover logical scheduling, not two-schedule timing domination,
   hardware interleavings, broader control-flow or certificate acceptance. *)
From Stdlib Require Import List Bool Arith Lia Sorting.Permutation.
From WcetProof Require Import RegisterIdentity MachineOwnership MachineInstructions MachineRoundCore
  MachineRoundFacts MachineRoundOrdering MachineRoundOwnership MachineRoundPrefix
  MachineRoundStructure MachineRoundObservations MachineResidualSeed MachineResidualSchedule MachineProgramRetirement MachineSnapshotProvenance MachineProgram MachineProgramOccurrences MachineProgramProgress MachineBlockingSoundness MachineProgramComposition
  MachineProgramPublicTermination MachineBlocking MachineBlockingPreservation.
Import ListNotations.
Local Open Scope nat_scope.

Lemma machine_residual_active_indices_unique slots first second earlier later :
  NoDup (flat_map machine_round_slot_id slots) ->
  nth_error slots earlier = Some (RoundActive first) ->
  nth_error slots later = Some (RoundActive second) ->
  machine_round_task_serial first = machine_round_task_serial second -> earlier = later.
Proof.
  revert earlier later. induction slots as [|slot slots IH]; intros earlier later Hnodup Hfirst Hsecond Hserial;
    destruct earlier as [|earlier],later as [|later]; simpl in Hfirst,Hsecond; try discriminate; auto.
  - inversion Hfirst; subst slot. simpl in Hnodup. inversion Hnodup as [|serial rest Hnot Htail]; subst.
    exfalso. apply Hnot. change (In (machine_round_task_serial first) (flat_map machine_round_slot_id slots)). rewrite Hserial. apply machine_round_active_serial_in.
    eapply nth_error_In; exact Hsecond.
  - inversion Hsecond; subst slot. simpl in Hnodup. inversion Hnodup as [|serial rest Hnot Htail]; subst.
    exfalso. apply Hnot. change (In (machine_round_task_serial second) (flat_map machine_round_slot_id slots)). rewrite <- Hserial. apply machine_round_active_serial_in.
    eapply nth_error_In; exact Hfirst.
  - f_equal. apply IH; auto. destruct slot as [reuse|task]; simpl in Hnodup; [exact Hnodup|].
    inversion Hnodup; assumption.
Qed.

Lemma machine_residual_admitted_indices_unique model core first second earlier later :
  machine_round_core_admitted model core = true ->
  nth_error (machine_round_slot_list (round_core_slots core)) earlier = Some (RoundActive first) ->
  nth_error (machine_round_slot_list (round_core_slots core)) later = Some (RoundActive second) ->
  machine_round_task_serial first = machine_round_task_serial second -> earlier = later.
Proof.
  intros Hadmitted. apply machine_residual_active_indices_unique.
  apply frame_nodupb_spec. unfold machine_round_core_admitted in Hadmitted.
  rewrite !andb_true_iff in Hadmitted. tauto.
Qed.

Definition machine_residual_actual_decode model core :=
  option_map machine_round_task_serial (machine_round_decoding model core).
Theorem machine_residual_actual_decode_guard model core task index instruction :
  machine_round_core_admitted model core = true ->
  nth_error (machine_round_slot_list (round_core_slots core)) index = Some (RoundActive task) ->
  round_core_task_phase task = RoundDI ->
  machine_round_instruction model (round_core_task_occurrence task) = Some instruction ->
  residual_chosen (machine_residual_actual_decode model core) (machine_round_task_serial task) =
    (machine_round_chosen (machine_round_decode_index (round_core_slots core)) index &&
      machine_round_dependencies_clear model core instruction).
Proof.
  intros Hadmitted Hslot Hphase Hi. apply Bool.eq_true_iff_eq.
  unfold machine_residual_actual_decode. split.
  - destruct (machine_round_decoding model core) as [selected|] eqn:Hdecode; [|discriminate].
    cbn [option_map residual_chosen]. intros Hserial. apply Nat.eqb_eq in Hserial.
    apply machine_round_decoding_spec in Hdecode as [chosen [operation [Hchosen [Hselected [Hdi [Hop Hclear]]]]]].
    assert (chosen = index) by (eapply machine_residual_admitted_indices_unique; eauto).
    subst chosen. rewrite Hslot in Hselected. inversion Hselected; subst selected.
    rewrite Hi in Hop. inversion Hop; subst operation.
    unfold machine_round_chosen. rewrite Hchosen,Nat.eqb_refl,Hclear. reflexivity.
  - rewrite andb_true_iff. intros [Hchosen Hclear].
    destruct (machine_round_decode_index (round_core_slots core)) as [chosen|] eqn:Hindex;
      [|discriminate]. cbn [machine_round_chosen] in Hchosen. apply Nat.eqb_eq in Hchosen. subst chosen.
    assert (Hdecode : machine_round_decoding model core = Some task).
    { apply machine_round_decoding_spec. exists index,instruction. auto. }
    rewrite Hdecode. cbn [option_map residual_chosen]. apply Nat.eqb_refl.
Qed.

Theorem machine_residual_actual_slot_advance model core index slot output :
  machine_round_core_admitted model core = true ->
  nth_error (machine_round_slot_list (round_core_slots core)) index = Some slot ->
  machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core)) index slot =
    RoundCoreSuccess output ->
  machine_residual_slot (machine_round_output_slot output) =
    flat_map (residual_advance (machine_residual_actual_decode model core)) (machine_residual_slot slot).
Proof.
  intros Hadmitted Hslot Hadvance. destruct slot as [reuse|task].
  - simpl in Hadvance. inversion Hadvance; reflexivity.
  - unfold machine_round_advance_slot in Hadvance.
    destruct (machine_round_instruction model (round_core_task_occurrence task)) as [instruction|] eqn:Hi;
      [|discriminate].
    destruct (round_core_task_phase task) eqn:Hphase.
    + inversion Hadvance; subst. unfold machine_residual_slot,residual_advance.
      cbn [flat_map]. rewrite Hphase. reflexivity.
    + rewrite <- (machine_residual_actual_decode_guard _ _ _ _ _ Hadmitted Hslot Hphase Hi) in Hadvance.
      destruct (residual_chosen (machine_residual_actual_decode model core)
        (machine_round_task_serial task)) eqn:Hselected;
        inversion Hadvance; subst; unfold machine_residual_slot,residual_advance;
        cbn [flat_map]; rewrite Hphase,Hselected; cbn [machine_round_output_slot]; rewrite ?Hphase; reflexivity.
    + destruct (machine_eval_concrete _ _ _) as [results|]; [|discriminate].
      inversion Hadvance; subst. unfold machine_residual_slot,residual_advance.
      cbn [flat_map]. rewrite Hphase. reflexivity.
    + inversion Hadvance; subst. unfold machine_residual_slot,residual_advance.
      cbn [flat_map]. rewrite Hphase. reflexivity.
Qed.

Theorem machine_residual_oldest_projection slots start :
  option_map snd (machine_round_oldest_di slots start) =
    residual_oldest_di (flat_map machine_residual_slot slots).
Proof.
  revert start. induction slots as [|[reuse|task] slots IH]; intros start; [reflexivity| |].
  - cbn [machine_round_oldest_di flat_map machine_residual_slot app]. apply IH.
  - cbn [machine_round_oldest_di flat_map machine_residual_slot app residual_oldest_di].
    rewrite <- (IH (S start)).
    destruct (round_core_task_phase task); try reflexivity.
    destruct (machine_round_oldest_di slots (S start)) as [[index serial]|]; simpl; [|reflexivity].
    unfold machine_round_task_serial. destruct (_ <=? _); reflexivity.
Qed.

Theorem machine_residual_reservations_projection model core resources :
  machine_observed_resources_agree model core resources ->
  machine_round_core_admitted model core = true ->
  machine_round_reservations model core = residual_reservations resources (machine_residual_seed core).
Proof.
  intros Hagree Hadmitted.
  pose proof (machine_round_admitted_slots _ _ Hadmitted) as Hslots.
  rewrite forallb_forall in Hslots.
  assert (Hlocal : forall slot, In slot (machine_round_slot_list (round_core_slots core)) ->
    machine_round_slot_reservations model slot =
      residual_reservations resources (machine_residual_slot slot)).
  { intros [reuse|task] Hin; [reflexivity|].
    specialize (Hslots _ Hin). change (machine_round_task_admitted model core task=true) in Hslots.
    destruct (machine_round_admitted_task_instruction _ _ _ Hslots) as [instruction Hi].
    unfold machine_round_slot_reservations,machine_residual_slot,residual_reservations.
    cbn [flat_map fst snd]. destruct (round_core_task_phase task); try reflexivity;
      rewrite Hi,(Hagree _ _ Hin Hi),app_nil_r; reflexivity. }
  unfold machine_round_reservations,machine_residual_seed.
  remember (machine_round_slot_list (round_core_slots core)) as slots.
  clear Heqslots Hslots Hagree Hadmitted.
  induction slots as [|slot slots IH]; [reflexivity|].
  cbn [flat_map]. unfold residual_reservations in *. rewrite flat_map_app.
  rewrite (Hlocal slot (or_introl eq_refl)). f_equal. apply IH.
  intros other Hin. apply Hlocal. right; exact Hin.
Qed.

Theorem machine_residual_decoding_projection model core resources :
  machine_observed_resources_agree model core resources ->
  machine_round_core_admitted model core = true ->
  machine_residual_actual_decode model core = residual_decoding resources (machine_residual_seed core).
Proof.
  intros Hagree Hadmitted.
  pose proof (machine_residual_oldest_projection (machine_round_slot_list (round_core_slots core)) 0) as Holdest.
  fold (machine_residual_seed core) in Holdest.
  unfold machine_residual_actual_decode,machine_round_decoding,machine_round_decode_index,residual_decoding.
  rewrite <- Holdest.
  destruct (machine_round_oldest_di (machine_round_slot_list (round_core_slots core)) 0)
    as [[index serial]|] eqn:Hselected; [|reflexivity].
  cbn [option_map fst snd].
  destruct (machine_round_oldest_di_exact _ _ _ _ Hselected)
    as [offset [task [Hindex [Hslot [Hphase Hserial]]]]].
  simpl in Hindex. subst index. rewrite Hslot,Hphase.
  pose proof (machine_round_admitted_slots _ _ Hadmitted) as Hslots.
  rewrite forallb_forall in Hslots.
  specialize (Hslots _ (nth_error_In _ _ Hslot)).
  change (machine_round_task_admitted model core task=true) in Hslots.
  destruct (machine_round_admitted_task_instruction _ _ _ Hslots) as [instruction Hi].
  rewrite Hi. unfold machine_round_dependencies_clear,residual_dependencies_clear.
  rewrite <- Hserial,(Hagree _ _ (nth_error_In _ _ Hslot) Hi).
  rewrite (machine_residual_reservations_projection _ _ _ Hagree Hadmitted).
  destruct (forallb _ _); simpl; [now rewrite Hserial|reflexivity].
Qed.

Lemma machine_residual_publication_permutation model core chosen issue first second third retirement :
  chosen = machine_round_reuse_index (round_core_slots core) ->
  (chosen = None -> machine_residual_slot (machine_round_issue_slot issue) = []) ->
  machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
    0 (round_core_slot0 (round_core_slots core)) = RoundCoreSuccess first ->
  machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
    1 (round_core_slot1 (round_core_slots core)) = RoundCoreSuccess second ->
  machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
    2 (round_core_slot2 (round_core_slots core)) = RoundCoreSuccess third ->
  Permutation
    (machine_residual_seed (machine_round_prepared_after
      (machine_round_publish_preparation model core chosen issue first second third retirement)))
    (machine_residual_slot (machine_round_output_slot first) ++
     machine_residual_slot (machine_round_output_slot second) ++
     machine_residual_slot (machine_round_output_slot third) ++
     machine_residual_slot (machine_round_issue_slot issue)).
Proof.
  intros Hchosen Hnone Hfirst Hsecond Hthird.
  destruct chosen as [index|].
  - symmetry in Hchosen. destruct (machine_round_reuse_selects_reusable _ _ Hchosen) as [reuse Hreuse].
    destruct index as [|[|[|index]]]; cbn [machine_round_slot_list nth_error] in Hreuse.
    + inversion Hreuse as [Ereuse]. rewrite Ereuse in Hfirst. cbn [machine_round_advance_slot] in Hfirst.
      inversion Hfirst; subst first.
      cbn [machine_residual_seed machine_round_publish_preparation machine_round_prepared_after
        round_core_slots machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2
        flat_map machine_round_chosen Nat.eqb machine_round_output_slot machine_residual_slot].
      rewrite !app_nil_r. cbn [app]. eapply Permutation_trans; [apply Permutation_app_comm|].
      rewrite <- app_assoc. reflexivity.
    + inversion Hreuse as [Ereuse]. rewrite Ereuse in Hsecond. cbn [machine_round_advance_slot] in Hsecond.
      inversion Hsecond; subst second.
      cbn [machine_residual_seed machine_round_publish_preparation machine_round_prepared_after
        round_core_slots machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2
        flat_map machine_round_chosen Nat.eqb machine_round_output_slot machine_residual_slot].
      rewrite !app_nil_r. cbn [app]. apply Permutation_app_head,Permutation_app_comm.
    + inversion Hreuse as [Ereuse]. rewrite Ereuse in Hthird. cbn [machine_round_advance_slot] in Hthird.
      inversion Hthird; subst third.
      cbn [machine_residual_seed machine_round_publish_preparation machine_round_prepared_after
        round_core_slots machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2
        flat_map machine_round_chosen Nat.eqb machine_round_output_slot machine_residual_slot].
      rewrite !app_nil_r. reflexivity.
    + destruct index; discriminate.
  - specialize (Hnone eq_refl).
    cbn [machine_residual_seed machine_round_publish_preparation machine_round_prepared_after
        round_core_slots machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2
        flat_map machine_round_chosen].
    rewrite Hnone. reflexivity.
Qed.

Definition machine_residual_offered model core :=
  match round_core_model_image model (round_core_fetch_pc core) with
  | None => None
  | Some _ => Some (negb (CacheLRU.cache_hit (round_core_cache core) (round_core_fetch_pc core))) end.

Lemma machine_residual_seed_length core :
  length (machine_residual_seed core) = machine_observed_live_count core.
Proof.
  unfold machine_observed_live_count. rewrite <- machine_residual_seed_ids,length_map. reflexivity.
Qed.

Lemma machine_residual_capacity core :
  (length (machine_residual_seed core) <? 3) = true <->
  exists index, machine_round_reuse_index (round_core_slots core) = Some index.
Proof. rewrite Nat.ltb_lt,machine_residual_seed_length. symmetry. apply machine_observed_reuse_count. Qed.

Lemma machine_residual_issue_projection model core issue :
  machine_round_prepare_issue model core = RoundCoreSuccess issue ->
  machine_residual_slot (machine_round_issue_slot issue) =
    (match machine_residual_offered model core with
     | None => []
     | Some extra => [(round_core_next_issue core,if extra then RoundMissFI else RoundDI)] end) /\
  option_map occurrence_number (machine_round_issue_occurrence issue) =
    option_map (fun _ => round_core_next_issue core) (machine_residual_offered model core).
Proof.
  unfold machine_round_prepare_issue,machine_residual_offered.
  destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))))
    as [sequential|reason]; [|discriminate].
  destruct (round_core_model_image model (round_core_fetch_pc core));
    [destruct (machine_round_instruction model (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))) as [instruction|]; [|discriminate]|];
    intros H; inversion H; subst issue; cbn [machine_round_issue_slot machine_round_issue_occurrence
      machine_residual_slot machine_round_task_serial round_core_task_occurrence occurrence_number
      option_map round_core_task_phase]; try (split; reflexivity).
  destruct (CacheLRU.cache_hit (round_core_cache core) (round_core_fetch_pc core)); split; reflexivity.
Qed.

Lemma machine_residual_chosen_issue_projection model core chosen issue :
  chosen = machine_round_reuse_index (round_core_slots core) ->
  (match chosen with
  | Some _ => machine_round_prepare_issue model core
  | None => RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
      (round_core_cache core) (round_core_fetch_pc core)) end) = RoundCoreSuccess issue ->
  machine_residual_slot (machine_round_issue_slot issue) =
    residual_fresh (machine_residual_offered model core) (machine_residual_seed core) (round_core_next_issue core) /\
  option_map occurrence_number (machine_round_issue_occurrence issue) =
    residual_issuing (machine_residual_offered model core) (machine_residual_seed core) (round_core_next_issue core).
Proof.
  intros Hchosen Hissue. unfold residual_fresh,residual_issuing.
  destruct chosen as [index|].
  - assert (Hcapacity : (length (machine_residual_seed core) <? 3)=true).
    { apply machine_residual_capacity. exists index; symmetry; exact Hchosen. }
    rewrite Hcapacity. destruct (machine_residual_issue_projection _ _ _ Hissue) as [Hslot Hfresh].
    split; [exact Hslot|]. rewrite Hfresh. destruct (machine_residual_offered model core); reflexivity.
  - assert (Hcapacity : (length (machine_residual_seed core) <? 3)=false).
    { apply Bool.not_true_is_false. intros Hcapacity. apply machine_residual_capacity in Hcapacity.
      destruct Hcapacity as [index Hindex]. rewrite <- Hchosen in Hindex. discriminate. }
    rewrite Hcapacity. inversion Hissue; subst issue. split; reflexivity.
Qed.

Theorem machine_residual_retiring_projection model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  map occurrence_number (machine_round_observed_retires prepared) =
    residual_retiring (machine_residual_seed core).
Proof.
  intro Hprepare. rewrite (machine_round_observed_retires_exact _ _ _ Hprepare).
  unfold machine_residual_seed. generalize (machine_round_slot_list (round_core_slots core)).
  intro slots. induction slots as [|[reuse|task] slots IH]; simpl; [reflexivity|exact IH|].
  unfold machine_round_slot_retired,machine_residual_slot,residual_retiring in *.
  destruct (round_core_task_phase task); simpl; rewrite IH; reflexivity.
Qed.

Theorem machine_residual_prepared_inventory model core resources prepared :
  machine_observed_resources_agree model core resources ->
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_residual_equivalent
    (machine_residual_view (machine_round_prepared_after prepared))
    (residual_after (machine_residual_step resources (machine_residual_offered model core)
      (machine_residual_view core))).
Proof.
  intros Hagree Hprepare.
  pose proof (machine_prepare_round_inputs _ _ _ Hprepare) as [_ [Hadmitted _]].
  pose proof (machine_residual_decoding_projection _ _ _ Hagree Hadmitted) as Hdecode.
  destruct (machine_prepare_round_execution _ _ _ Hprepare)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretirement Hprepared]]]]]]]]]]]].
  destruct (machine_residual_chosen_issue_projection _ _ _ _ Hchosen Hissue) as [Hfresh Hissuing].
  assert (Hempty : chosen=None -> machine_residual_slot (machine_round_issue_slot issue)=[]).
  { intros Hnone. rewrite Hnone in Hissue. inversion Hissue; reflexivity. }
  pose proof (machine_residual_publication_permutation _ _ _ _ _ _ _ retirement Hchosen Hempty Hfirst Hsecond Hthird) as Hperm.
  rewrite <- Hprepared in Hperm.
  pose proof (machine_residual_actual_slot_advance _ _ 0 _ _ Hadmitted eq_refl Hfirst) as Hout0.
  pose proof (machine_residual_actual_slot_advance _ _ 1 _ _ Hadmitted eq_refl Hsecond) as Hout1.
  pose proof (machine_residual_actual_slot_advance _ _ 2 _ _ Hadmitted eq_refl Hthird) as Hout2.
  unfold machine_residual_equivalent. cbn [machine_residual_view machine_residual_step residual_after
    residual_next_issue residual_live]. split.
  - rewrite <- Hissuing,Hprepared.
    cbn [machine_round_publish_preparation machine_round_prepared_after round_core_next_issue].
    destruct (machine_round_issue_occurrence issue); reflexivity.
  - rewrite Hfresh,Hout0,Hout1,Hout2,Hdecode in Hperm.
    unfold machine_residual_seed at 3.
    cbn [machine_round_slot_list flat_map]. rewrite !flat_map_app. cbn [flat_map].
    rewrite !app_nil_r,<- !app_assoc. exact Hperm.
Qed.

Definition machine_residual_preparation_view model core prepared :=
  MachineResidualPrepared (machine_residual_view (machine_round_prepared_after prepared))
    (option_map (fun event => occurrence_number (fst event)) (machine_round_prepared_fetch prepared))
    (machine_residual_actual_decode model core)
    (map occurrence_number (machine_round_observed_retires prepared)).

Theorem machine_residual_preparation_matches model core resources prepared :
  machine_observed_resources_agree model core resources ->
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_residual_prepared_equivalent (machine_residual_preparation_view model core prepared)
    (machine_residual_step resources (machine_residual_offered model core) (machine_residual_view core)).
Proof.
  intros Hagree Hprepare.
  unfold machine_residual_prepared_equivalent.
  split; [eapply machine_residual_prepared_inventory; eauto|].
  cbn [machine_residual_preparation_view machine_residual_step machine_residual_view
    residual_issue residual_decode residual_retires residual_live residual_next_issue].
  split.
  - destruct (machine_prepare_round_execution _ _ _ Hprepare)
      as [chosen [issue [first [second [third [retirement
        [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretirement Hprepared]]]]]]]]]]]].
    pose proof (machine_snapshot_retirement_valid _ _ _ _ _ _ Hfirst Hsecond Hthird Hretirement) as Hvalid.
    rewrite Hprepared,(machine_snapshot_publication_fetch _ _ _ _ _ _ _ _ Hvalid).
    pose proof (proj2 (machine_residual_chosen_issue_projection _ _ _ _ Hchosen Hissue)) as Hfresh.
    rewrite <- Hfresh. destruct (machine_round_issue_occurrence issue); reflexivity.
  - split.
    + apply machine_residual_decoding_projection; [exact Hagree|].
      exact (proj1 (proj2 (machine_prepare_round_inputs _ _ _ Hprepare))).
    + rewrite (machine_residual_retiring_projection _ _ _ Hprepare). reflexivity.
Qed.

Corollary machine_program_residual_preparation_matches program parameters core prepared :
  machine_program_occurrences_aligned program core ->
  machine_prepare_round (machine_program_model program parameters) core = RoundCoreSuccess prepared ->
  machine_residual_prepared_equivalent
    (machine_residual_preparation_view (machine_program_model program parameters) core prepared)
    (machine_residual_step (machine_program_resources program)
      (machine_residual_offered (machine_program_model program parameters) core) (machine_residual_view core)).
Proof.
  intros Haligned Hprepare. apply machine_residual_preparation_matches; [|exact Hprepare].
  now apply machine_program_source_resources_agree.
Qed.

Print Assumptions machine_residual_preparation_matches.
Print Assumptions machine_program_residual_preparation_matches.

Lemma machine_residual_equivalent_trans first second third :
  machine_residual_equivalent first second -> machine_residual_equivalent second third ->
  machine_residual_equivalent first third.
Proof. intros [Hfirst Pfirst] [Hsecond Psecond]. split; [congruence|]. eapply Permutation_trans; eauto. Qed.
Lemma machine_residual_prepared_equivalent_trans first second third :
  machine_residual_prepared_equivalent first second -> machine_residual_prepared_equivalent second third ->
  machine_residual_prepared_equivalent first third.
Proof.
  intros [Hfirst [Ifirst [Dfirst Rfirst]]] [Hsecond [Isecond [Dsecond Rsecond]]].
  split; [eapply machine_residual_equivalent_trans; eauto|]. repeat split; try congruence.
  eapply Permutation_trans; eauto.
Qed.

Inductive machine_residual_actual_trace model : machine_round_core ->
    list (option bool) -> list machine_residual_prepared -> machine_round_core -> Prop :=
| machine_residual_actual_nil core : machine_residual_actual_trace model core [] [] core
| machine_residual_actual_cons core prepared service inputs steps final :
    machine_prepare_round model core = RoundCoreSuccess prepared ->
    machine_residual_actual_trace model
      (machine_round_set_service (machine_round_prepared_after prepared) service) inputs steps final ->
    machine_residual_actual_trace model core (machine_residual_offered model core::inputs)
      (machine_residual_preparation_view model core prepared::steps) final.

Lemma machine_residual_admitted_round_prepared model departures history core event final_history after :
  machine_admitted_round model departures history core event final_history after ->
  exists prepared service, machine_prepare_round model core = RoundCoreSuccess prepared /\
    after = machine_round_set_service (machine_round_prepared_after prepared) service.
Proof.
  intros Hround. destruct (machine_admitted_round_executable _ _ _ _ _ _ _ Hround)
    as [Hbegin|[_ [departure [_ Hresume]]]].
  - eapply machine_round_begin_completed_preparation; eauto.
  - eapply machine_round_resume_completed_preparation; eauto.
Qed.

Theorem machine_program_residual_run_from_equivalent
    program parameters departures history core events final_history after :
  machine_program_admitted program = true -> machine_program_cursor program core ->
  machine_program_occurrences_aligned program core ->
  machine_admitted_run (machine_program_model program parameters) departures history core events final_history after ->
  forall initial, machine_residual_equivalent (machine_residual_view core) initial ->
  exists inputs actual_steps scheduler_steps final,
    machine_residual_actual_trace (machine_program_model program parameters) core inputs actual_steps after /\
    machine_residual_run (machine_program_resources program) initial inputs scheduler_steps final /\
    Forall2 machine_residual_prepared_equivalent actual_steps scheduler_steps /\
    machine_residual_equivalent (machine_residual_view after) final /\
    length inputs = length events.
Proof.
  intros Hprogram Hcursor Haligned Hrun. revert Hcursor Haligned.
  induction Hrun as [history core|history core event middle_history middle rest final_history after Hround Hrun IH];
    intros Hcursor Haligned initial Hequiv.
  - exists [],[],[],initial. split; [constructor|]. split; [constructor|]. split; [constructor|]. auto.
  - destruct (machine_program_round_preserves_occurrences_aligned _ _ _ _ _ _ _ _
      Hprogram Hcursor Haligned Hround) as [Hmiddlecursor Hmiddlealigned].
    destruct (machine_residual_admitted_round_prepared _ _ _ _ _ _ _ Hround)
      as [prepared [service [Hprepare Hmiddle]]].
    pose proof (machine_program_residual_preparation_matches _ _ _ _ Haligned Hprepare) as Hmatched.
    pose proof (machine_residual_step_permutation (machine_program_resources program)
      (machine_residual_offered (machine_program_model program parameters) core) _ _ Hequiv) as Hpermuted.
    pose proof (machine_residual_prepared_equivalent_trans _ _ _ Hmatched Hpermuted) as Hstep.
    assert (Hnext : machine_residual_equivalent (machine_residual_view middle)
      (residual_after (machine_residual_step (machine_program_resources program)
        (machine_residual_offered (machine_program_model program parameters) core) initial))).
    { rewrite Hmiddle. exact (proj1 Hstep). }
    destruct (IH Hmiddlecursor Hmiddlealigned _ Hnext)
      as [inputs [actual_steps [scheduler_steps [final [Htrace [Hscheduler [Hsteps [Hfinal Hlength]]]]]]]].
    exists (machine_residual_offered (machine_program_model program parameters) core::inputs),
      (machine_residual_preparation_view (machine_program_model program parameters) core prepared::actual_steps),
      (machine_residual_step (machine_program_resources program)
        (machine_residual_offered (machine_program_model program parameters) core) initial::scheduler_steps), final.
    split.
    + eapply machine_residual_actual_cons with (service:=service); [exact Hprepare|]. now rewrite <- Hmiddle.
    + split; [now constructor|]. split; [now constructor|]. split; [exact Hfinal|simpl; lia].
Qed.

Corollary machine_program_residual_run
    program parameters departures history core events final_history after :
  machine_program_admitted program = true -> machine_program_cursor program core ->
  machine_program_occurrences_aligned program core ->
  machine_admitted_run (machine_program_model program parameters) departures history core events final_history after ->
  exists inputs actual_steps scheduler_steps final,
    machine_residual_actual_trace (machine_program_model program parameters) core inputs actual_steps after /\
    machine_residual_run (machine_program_resources program) (machine_residual_view core) inputs scheduler_steps final /\
    Forall2 machine_residual_prepared_equivalent actual_steps scheduler_steps /\
    machine_residual_equivalent (machine_residual_view after) final /\
    length inputs = length events.
Proof.
  intros Hprogram Hcursor Haligned Hrun.
  eapply machine_program_residual_run_from_equivalent; eauto. split; reflexivity.
Qed.

Print Assumptions machine_program_residual_run.

Corollary machine_program_public_prefix_residual
    program parameters departures before public_inputs after :
  machine_program_admitted program = true ->
  machine_program_cursor program (machine_blocking_core (snd before)) ->
  machine_program_occurrences_aligned program (machine_blocking_core (snd before)) ->
  machine_program_public_path program parameters departures before public_inputs after ->
  exists inputs actual_steps scheduler_steps final,
    machine_residual_actual_trace (machine_program_model program parameters)
      (machine_blocking_core (snd before)) inputs actual_steps (machine_blocking_core (snd after)) /\
    machine_residual_run (machine_program_resources program)
      (machine_residual_view (machine_blocking_core (snd before))) inputs scheduler_steps final /\
    Forall2 machine_residual_prepared_equivalent actual_steps scheduler_steps /\
    machine_residual_equivalent (machine_residual_view (machine_blocking_core (snd after))) final.
Proof.
  intros Hprogram Hcursor Haligned Hpath.
  destruct (machine_program_public_path_projects _ _ _ _ _ _ Hpath) as [events Hrun].
  destruct (machine_program_residual_run _ _ _ _ _ _ _ _ Hprogram Hcursor Haligned Hrun)
    as [inputs [actual_steps [scheduler_steps [final [Hactual [Hscheduler [Hsteps [Hfinal Hlength]]]]]]]].
  exists inputs,actual_steps,scheduler_steps,final. auto.
Qed.

Print Assumptions machine_program_public_prefix_residual.
