(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Actual ordinary machine observations determine source-tagged snapshot words.
   An arbitrary well-formed live entry supports a deterministic MUST snapshot
   calculation: values need not equal concrete task snapshots. Issue stores
   the post-access cache and retirement consumes the oldest live snapshot.

   Concrete LR event semantics can be instrumented with these calculated
   retirement operands because concrete retirement is zero-time identity.
   These adapters do not assert that independently scheduled concrete/must
   prefixes share a nonidle word or compare their numbers of rounds. Those
   seeded-scheduler obligations remain separate. No hidden entry reachability,
   producer cache value, identical hit classification or past schedule is used. *)
From Stdlib Require Import List Bool Arith ZArith Lia Sorting.Permutation.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineRoundFacts MachineRoundPrefix
  MachineRoundOwnership MachineRoundOrdering MachineRoundObservations MachineSnapshotProvenance
  MachineResidualSchedule MachineResidualProjection MachineProgram MachineProgramOccurrences MachineProgramProgress
  CacheLRU LRFetchSemantics LRFetchSnapshots LRPipelineTiming PipelineSnapshotAdmission MachineRoundFetch.
Import ListNotations.
Local Open Scope nat_scope.

Definition machine_snapshot_tag (event : machine_round_observation) : @lr_snapshot_event nat Z :=
  match event with
  | RoundFetchObservation occurrence _ => LRSnapshotIssue (occurrence_number occurrence) (occurrence_address occurrence)
  | RoundRetireObservation occurrence _ _ => LRSnapshotRetire (occurrence_number occurrence) end.
Definition machine_prepared_snapshot_word prepared :=
  match machine_round_prepared_fetch prepared with
  | Some _ => map machine_snapshot_tag (machine_round_prepared_events prepared)
  | None => LRSnapshotIdle :: map machine_snapshot_tag (machine_round_prepared_events prepared) end.
Definition machine_residual_round prepared :=
  {| lr_pipeline_issue_id := residual_issue prepared; lr_pipeline_retired_ids := residual_retires prepared |}.

Lemma machine_snapshot_retirement_tag suffix :
  Forall machine_round_retirement_event suffix ->
  map machine_snapshot_tag suffix =
    map (@LRSnapshotRetire nat Z) (map occurrence_number (flat_map machine_round_event_retired suffix)).
Proof.
  intros Hsuffix; induction Hsuffix as [|event rest Hretire Hrest IH]; [reflexivity|].
  destruct event; [contradiction|]. simpl; rewrite IH; reflexivity.
Qed.

Theorem machine_prepared_snapshot_word_shape model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_prepared_snapshot_word prepared =
    (match machine_round_prepared_fetch prepared with
     | Some (occurrence,_) => LRSnapshotIssue (occurrence_number occurrence) (occurrence_address occurrence)
     | None => LRSnapshotIdle end) ::
    map (@LRSnapshotRetire nat Z) (map occurrence_number (machine_round_observed_retires prepared)).
Proof.
  intros Hprepare. destruct (machine_prepare_cache_view _ _ _ Hprepare) as [suffix [Hretire [_ Hview]]].
  unfold machine_prepared_snapshot_word,machine_round_observed_retires.
  destruct (machine_round_prepared_fetch prepared) as [[occurrence hit]|]; destruct Hview as [Hevents _];
    rewrite Hevents; simpl; rewrite machine_snapshot_retirement_tag by exact Hretire; reflexivity.
Qed.

Theorem machine_prepared_fetch_identity model core prepared occurrence hit :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_prepared_fetch prepared = Some (occurrence,hit) ->
  occurrence = InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core).
Proof.
  intros Hprepare Hfetch.
  destruct (machine_prepare_round_execution _ _ _ Hprepare)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretirement Hprepared]]]]]]]]]]]].
  pose proof (machine_snapshot_retirement_valid _ _ _ _ _ _ Hfirst Hsecond Hthird Hretirement) as Hvalid.
  rewrite Hprepared,(machine_snapshot_publication_fetch _ _ _ _ _ _ _ _ Hvalid) in Hfetch.
  destruct (machine_round_issue_occurrence issue) as [fresh|] eqn:Hfresh; [|discriminate].
  inversion Hfetch; subst fresh. destruct chosen; [|inversion Hissue; subst; discriminate].
  exact (proj1 (machine_round_issue_fresh _ _ _ _ Hissue Hfresh)).
Qed.

Theorem machine_program_prepared_snapshot_word program parameters core prepared :
  machine_program_cursor program core ->
  machine_prepare_round (machine_program_model program parameters) core = RoundCoreSuccess prepared ->
  machine_prepared_snapshot_word prepared =
    lr_pipeline_round_word (machine_program_address program)
      (machine_residual_round (machine_residual_preparation_view (machine_program_model program parameters) core prepared)).
Proof.
  intros [_ Hcursor] Hprepare. rewrite (machine_prepared_snapshot_word_shape _ _ _ Hprepare).
  unfold lr_pipeline_round_word,machine_residual_round,machine_residual_preparation_view.
  cbn [lr_pipeline_issue_id lr_pipeline_retired_ids residual_issue residual_retires].
  destruct (machine_round_prepared_fetch prepared) as [[occurrence hit]|] eqn:Hfetch; [|reflexivity].
  rewrite (machine_prepared_fetch_identity _ _ _ _ _ Hprepare Hfetch). simpl. now rewrite Hcursor.
Qed.

Lemma machine_snapshot_short_permutation {A : Type} (first second : list A) :
  length first <= 1 -> Permutation first second -> first = second.
Proof.
  intros Hlength Hperm. destruct first as [|a [|b rest]]; simpl in Hlength; try lia.
  - now apply Permutation_nil in Hperm.
  - now apply Permutation_length_1_inv in Hperm.
Qed.

Theorem machine_program_residual_snapshot_word program parameters core prepared :
  machine_program_cursor program core -> machine_program_occurrences_aligned program core ->
  machine_prepare_round (machine_program_model program parameters) core = RoundCoreSuccess prepared ->
  machine_prepared_snapshot_word prepared =
    lr_pipeline_round_word (machine_program_address program)
      (machine_residual_round (machine_residual_step (machine_program_resources program)
        (machine_residual_offered (machine_program_model program parameters) core) (machine_residual_view core))).
Proof.
  intros Hcursor Haligned Hprepare.
  rewrite (machine_program_prepared_snapshot_word _ _ _ _ Hcursor Hprepare).
  destruct (machine_program_residual_preparation_matches _ _ _ _ Haligned Hprepare)
    as [_ [Hissue [_ Hretire]]].
  unfold lr_pipeline_round_word,machine_residual_round.
  cbn [lr_pipeline_issue_id lr_pipeline_retired_ids]. rewrite Hissue.
  f_equal. f_equal. apply machine_snapshot_short_permutation; [|exact Hretire].
  cbn [machine_residual_preparation_view residual_retires]. rewrite length_map.
  eapply machine_round_observed_retires_at_most_one; eauto.
Qed.

Definition machine_snapshot_issued prepared : bool :=
  match machine_round_prepared_fetch prepared with Some _ => true | None => false end.

Theorem machine_snapshot_prepared_next model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  round_core_next_issue (machine_round_prepared_after prepared) =
    if machine_snapshot_issued prepared then S (round_core_next_issue core) else round_core_next_issue core.
Proof.
  intros Hprepare.
  destruct (machine_prepare_round_execution _ _ _ Hprepare)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretirement Hprepared]]]]]]]]]]]].
  pose proof (machine_snapshot_retirement_valid _ _ _ _ _ _ Hfirst Hsecond Hthird Hretirement) as Hvalid.
  unfold machine_snapshot_issued. rewrite Hprepared,(machine_snapshot_publication_fetch _ _ _ _ _ _ _ _ Hvalid).
  cbn [machine_round_publish_preparation machine_round_prepared_after round_core_next_issue].
  destruct (machine_round_issue_occurrence issue); reflexivity.
Qed.

Definition machine_residual_snapshot_words (address : nat -> Z) steps :=
  flat_map (fun step => lr_pipeline_round_word address (machine_residual_round step)) steps.

Section SnapshotSupport.
Context {MustCache : Type}.
Variable must_access : MustCache -> Z -> MustCache.
Variable must_join : MustCache -> MustCache -> MustCache.

Definition machine_snapshot_interval (state : @lr_snapshot_state nat MustCache) retired next :=
  retired <= next /\ forall serial,
    (exists snapshot, lr_snapshot_saved state serial = Some snapshot) <->
    retired <= serial /\ serial < next.

Lemma machine_snapshot_interval_absent state retired next serial :
  machine_snapshot_interval state retired next ->
  (serial < retired \/ next <= serial) -> lr_snapshot_saved state serial = None.
Proof.
  intros [_ Hsupport] Houtside. destruct (lr_snapshot_saved state serial) eqn:Hsaved; [|reflexivity].
  assert (exists snapshot, lr_snapshot_saved state serial = Some snapshot) by eauto.
  apply Hsupport in H; lia.
Qed.

Lemma machine_snapshot_interval_issue state retired next address :
  machine_snapshot_interval state retired next ->
  exists after, lr_snapshot_step Nat.eq_dec must_access must_join
    (LRSnapshotIssue next address) state = Some (LRFetch address,after) /\
    machine_snapshot_interval after retired (S next).
Proof.
  intros Hinterval. pose proof (machine_snapshot_interval_absent _ _ _ _ Hinterval (or_intror (Nat.le_refl _))) as Hnone.
  cbn [lr_snapshot_step]; rewrite Hnone. eexists; split; [reflexivity|].
  destruct Hinterval as [Hle Hsupport]. split; [lia|]. intros serial; simpl.
  destruct (Nat.eq_dec serial next) as [->|Hneq].
  - rewrite lr_snapshot_write_same. split; [intros _; lia|intros _; eauto].
  - rewrite lr_snapshot_write_other by exact Hneq. rewrite Hsupport. lia.
Qed.

Lemma machine_snapshot_interval_retire state retired next :
  machine_snapshot_interval state retired next -> retired < next ->
  exists snapshot after, lr_snapshot_step Nat.eq_dec must_access must_join
    (LRSnapshotRetire retired) state = Some (LRFetchRetire snapshot,after) /\
    machine_snapshot_interval after (S retired) next.
Proof.
  intros [Hle Hsupport] Hlt.
  destruct (proj2 (Hsupport retired) ltac:(lia)) as [snapshot Hsaved].
  cbn [lr_snapshot_step]; rewrite Hsaved. do 2 eexists; split; [reflexivity|].
  split; [lia|]. intros serial; simpl.
  destruct (Nat.eq_dec serial retired) as [->|Hneq].
  - rewrite lr_snapshot_write_same. split; [intros [value H]; discriminate|lia].
  - rewrite lr_snapshot_write_other by exact Hneq. rewrite Hsupport. lia.
Qed.

Theorem machine_snapshot_interval_round state retired next (issue : bool) address retires :
  machine_snapshot_interval state retired next ->
  (retires = [] \/ retires = [retired] /\ retired < next) ->
  exists outputs after,
    lr_snapshot_expand Nat.eq_dec must_access must_join
      ((if issue then LRSnapshotIssue next address else LRSnapshotIdle) ::
         map (@LRSnapshotRetire nat Z) retires) state = Some (outputs,after) /\
    machine_snapshot_interval after (retired + length retires)
      (if issue then S next else next).
Proof.
  intros Hinterval Hretires.
  assert (Hfirst : exists event middle,
    lr_snapshot_step Nat.eq_dec must_access must_join
      (if issue then LRSnapshotIssue next address else LRSnapshotIdle) state = Some (event,middle) /\
    machine_snapshot_interval middle retired (if issue then S next else next)).
  { destruct issue.
    - destruct (machine_snapshot_interval_issue _ _ _ address Hinterval) as [middle [Hstep Hmiddle]]. eauto.
    - exists LRFetchIdle,state; split; [reflexivity|exact Hinterval]. }
  destruct Hfirst as [event [middle [Hfirst Hmiddle]]].
  destruct Hretires as [->|[-> Hlt]].
  - exists [event],middle. split; [cbn [map lr_snapshot_expand]; now rewrite Hfirst|].
    now rewrite Nat.add_0_r.
  - assert (Hlt' : retired < (if issue then S next else next)) by (destruct issue; lia).
    destruct (machine_snapshot_interval_retire _ _ _ Hmiddle Hlt') as [snapshot [after [Hstep Hafter]]].
    exists [event;LRFetchRetire snapshot],after. split.
    + cbn [map lr_snapshot_expand]; rewrite Hfirst,Hstep; reflexivity.
    + cbn [length]; replace (retired+1) with (S retired) by lia; exact Hafter.
Qed.

Theorem machine_prepared_snapshot_expands model core prepared retired state :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_ordered core -> machine_round_live_interval core retired ->
  machine_snapshot_interval state retired (round_core_next_issue core) ->
  exists outputs after,
    lr_snapshot_expand Nat.eq_dec must_access must_join
      (machine_prepared_snapshot_word prepared) state = Some (outputs,after) /\
    machine_snapshot_interval after (retired + length (machine_round_observed_retires prepared))
      (round_core_next_issue (machine_round_prepared_after prepared)).
Proof.
  intros Hprepare Hordered Hlive Hsupport.
  assert (Hretire : map occurrence_number (machine_round_observed_retires prepared) = [] \/
    map occurrence_number (machine_round_observed_retires prepared) = [retired] /\ retired < round_core_next_issue core).
  { destruct (machine_round_retire_interval_word _ _ _ _ Hprepare Hordered Hlive)
      as [Hnone|[occurrence [Hword [Hnumber Hlt]]]].
    - left; now rewrite Hnone.
    - right; rewrite Hword; simpl; rewrite Hnumber; auto. }
  pose proof (machine_snapshot_interval_round state retired (round_core_next_issue core)
    (machine_snapshot_issued prepared) (round_core_fetch_pc core)
    (map occurrence_number (machine_round_observed_retires prepared)) Hsupport Hretire) as Hround.
  destruct Hround as [outputs [after [Hexpand Hafter]]].
  exists outputs,after; split.
  - rewrite (machine_prepared_snapshot_word_shape _ _ _ Hprepare).
    unfold machine_snapshot_issued in Hexpand.
    destruct (machine_round_prepared_fetch prepared) as [[occurrence hit]|] eqn:Hfetch; [|exact Hexpand].
    rewrite (machine_prepared_fetch_identity _ _ _ _ _ Hprepare Hfetch); exact Hexpand.
  - rewrite (machine_snapshot_prepared_next _ _ _ Hprepare).
    now rewrite length_map in Hafter.
Qed.


Theorem machine_program_trace_snapshot_expands program parameters core inputs steps final :
  machine_program_admitted program = true ->
  machine_residual_actual_trace (machine_program_model program parameters) core inputs steps final ->
  machine_program_cursor program core -> machine_round_ordered core ->
  forall retired state, machine_round_live_interval core retired ->
  machine_snapshot_interval state retired (round_core_next_issue core) ->
  exists outputs after,
    lr_snapshot_expand Nat.eq_dec must_access must_join
      (machine_residual_snapshot_words (machine_program_address program) steps) state = Some (outputs,after) /\
    machine_snapshot_interval after (retired + length (flat_map residual_retires steps))
      (round_core_next_issue final).
Proof.
  intros Hprogram Htrace. induction Htrace as [core|core prepared service inputs steps final Hprepare Htrace IH];
    intros Hcursor Hordered retired state Hlive Hsupport.
  - exists [],state; split; [reflexivity|]. now rewrite Nat.add_0_r.
  - destruct (machine_prepared_snapshot_expands _ _ _ _ _ Hprepare Hordered Hlive Hsupport)
      as [outputs [middle [Hexpand Hmiddle]]].
    assert (Hcursor' : machine_program_cursor program
      (machine_round_set_service (machine_round_prepared_after prepared) service)).
    { eapply machine_program_cursor_preserved; eauto. }
    assert (Hordered' : machine_round_ordered
      (machine_round_set_service (machine_round_prepared_after prepared) service)).
    { eapply machine_prepare_round_preserves_ordering; eauto. }
    assert (Hlive' : machine_round_live_interval
      (machine_round_set_service (machine_round_prepared_after prepared) service)
      (retired+length (machine_round_observed_retires prepared))).
    { eapply machine_prepare_round_preserves_live_interval; eauto. }
    destruct (IH Hcursor' Hordered' _ middle Hlive' Hmiddle)
      as [tail [after [Htail Hafter]]].
    exists (outputs++tail),after. split.
    + cbn [machine_residual_snapshot_words flat_map].
      rewrite <- (machine_program_prepared_snapshot_word _ _ _ _ Hcursor Hprepare).
      eapply pipeline_snapshot_expand_append; eauto.
    + cbn [flat_map machine_residual_preparation_view residual_retires].
      rewrite length_app,length_map. rewrite <- Nat.add_assoc in Hafter. exact Hafter.
Qed.

End SnapshotSupport.

Print Assumptions machine_program_residual_snapshot_word.
Print Assumptions machine_snapshot_interval_round.

Print Assumptions machine_program_trace_snapshot_expands.

Definition machine_fetch_skeleton {Payload : Type} (event : @lr_fetch_event Z Payload) : @lr_fetch_event Z unit :=
  match event with
  | LRFetch address => LRFetch address | LRFetchIdle => LRFetchIdle
  | LRFetchRetire _ => LRFetchRetire tt | LRFetchControl _ => LRFetchControl tt end.
Definition machine_snapshot_skeleton (event : @lr_snapshot_event nat Z) : @lr_fetch_event Z unit :=
  match event with
  | LRSnapshotIssue _ address => LRFetch address | LRSnapshotIdle => LRFetchIdle
  | LRSnapshotRetire _ => LRFetchRetire tt | LRSnapshotControl _ => LRFetchControl tt end.

Theorem machine_snapshot_expansion_skeleton {MustCache : Type} must_access must_join events state outputs after :
  @lr_snapshot_expand nat Z MustCache Nat.eq_dec must_access must_join events state = Some (outputs,after) ->
  map machine_fetch_skeleton outputs = map machine_snapshot_skeleton events.
Proof.
  revert state outputs after; induction events as [|event rest IH]; intros state outputs after Hexpand.
  - inversion Hexpand; reflexivity.
  - destruct event; cbn [lr_snapshot_expand lr_snapshot_step] in Hexpand;
      try (destruct (lr_snapshot_saved state occurrence) eqn:Hsaved; try discriminate);
      destruct (lr_snapshot_expand Nat.eq_dec must_access must_join rest _) as [[tail last]|] eqn:Hrest;
      try discriminate; inversion Hexpand; subst; simpl; rewrite (IH _ _ _ Hrest); reflexivity.
Qed.

Theorem machine_fetch_run_repayload {ConcreteCache First Second : Type}
    (concrete_hit : ConcreteCache -> Z -> bool) (concrete_access : ConcreteCache -> Z -> ConcreteCache)
    theta rho request_size before after
    (events : list (@lr_fetch_event Z First)) (outputs : list (@lr_fetch_event Z Second)) :
  lr_fetch_run concrete_hit concrete_access theta rho request_size events before after ->
  map machine_fetch_skeleton events = map machine_fetch_skeleton outputs ->
  lr_fetch_run concrete_hit concrete_access theta rho request_size outputs before after.
Proof.
  intros Hrun. revert outputs; induction Hrun as [state|event rest before middle after Hstep Hrun IH];
    intros outputs Hshape.
  - destruct outputs; [constructor|discriminate].
  - destruct outputs as [|output tail]; [discriminate|]. simpl in Hshape.
    injection Hshape as Hevent Htail. econstructor; [|now apply IH].
    destruct Hstep; destruct output; simpl in Hevent; try discriminate; inversion Hevent; subst;
      constructor; assumption.
Qed.

Theorem machine_prepared_snapshot_skeleton prepared :
  map machine_fetch_skeleton (machine_prepared_fetch_word prepared) =
  map machine_snapshot_skeleton (machine_prepared_snapshot_word prepared).
Proof.
  unfold machine_prepared_fetch_word,machine_prepared_snapshot_word.
  assert (Hmap : map machine_fetch_skeleton (map machine_fetch_observation (machine_round_prepared_events prepared)) =
    map machine_snapshot_skeleton (map machine_snapshot_tag (machine_round_prepared_events prepared))).
  { rewrite !map_map. apply map_ext; intros event; destruct event; reflexivity. }
  destruct (machine_round_prepared_fetch prepared); simpl; now rewrite Hmap.
Qed.

Theorem machine_prepared_expansion_actual_run {MustCache : Type} model core prepared after
    must_access must_join state outputs last :
  @lr_snapshot_expand nat Z MustCache Nat.eq_dec must_access must_join
    (machine_prepared_snapshot_word prepared) state = Some (outputs,last) ->
  machine_fetch_actual_run model (machine_prepared_fetch_word prepared) core after ->
  lr_fetch_run (@cache_hit Z Z) (machine_fetch_access model)
    (round_core_model_theta model) (round_core_model_rho model) (round_core_model_request_size model)
    outputs (machine_fetch_view core) (machine_fetch_view after).
Proof.
  intros Hexpand Hrun. eapply machine_fetch_run_repayload; [exact Hrun|].
  rewrite machine_prepared_snapshot_skeleton.
  symmetry. eapply machine_snapshot_expansion_skeleton; exact Hexpand.
Qed.

Print Assumptions machine_snapshot_expansion_skeleton.
Print Assumptions machine_fetch_run_repayload.
Print Assumptions machine_prepared_expansion_actual_run.
