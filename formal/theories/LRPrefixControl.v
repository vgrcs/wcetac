(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Causal cache publication at a selected control boundary. The executable
   round below expands the gated round BEFORE discarding younger ownership.
   It is observationally equal to discarding before that round: emitted
   events, global cache and retained snapshot lookups agree. This does not
   equate irrelevant task buffers or undo previously issued accesses.

   The initial-control case is separate: its sole first issue MUST publish
   the post-access cache before any discard. No future ordinary schedule,
   completion of younger work, or endpoint timing bound is used here.
   The remaining source-task realization and architectural commitment
   obligations are not asserted by this cache/scheduler adapter. *)
From Stdlib Require Import List Bool Arith Lia ZArith QArith Lqa.
From WcetProof Require Import PipelineObserved LRFetchSemantics LRFetchSnapshots
  LRSemantics LRControlSnapshots LRPrefixProduct PipelineControlTasks PipelineSelectedPrefix.
Import ListNotations.

Section PrefixControl.
Context {Address Cache : Type}.
Variable address : nat -> Address.
Variable must_hit : Cache -> Address -> bool.
Variable must_access : Cache -> Address -> Cache.
Variable must_join : Cache -> Cache -> Cache.

Definition lr_snapshot_observes (a b : @lr_snapshot_state nat Cache) :=
  lr_snapshot_cache a = lr_snapshot_cache b /\
  forall i, lr_snapshot_saved a i = lr_snapshot_saved b i.

Lemma lr_snapshot_observes_refl state : lr_snapshot_observes state state.
Proof. split; reflexivity. Qed.
Lemma lr_snapshot_observes_sym first second :
  lr_snapshot_observes first second -> lr_snapshot_observes second first.
Proof. intros [Hcache Hsaved]. split; [symmetry; assumption|intros; symmetry; apply Hsaved]. Qed.
Lemma lr_snapshot_observes_trans first second third :
  lr_snapshot_observes first second -> lr_snapshot_observes second third ->
  lr_snapshot_observes first third.
Proof. intros [Ha Hsa] [Hb Hsb]. split; [congruence|intros i; rewrite Hsa,Hsb; reflexivity]. Qed.

Definition lr_selected_round_word prefix : list (@lr_snapshot_event nat Address) :=
  LRSnapshotIdle :: if observed_retire_enabled prefix
    then [LRSnapshotControl (observed_retired prefix)] else [].

(* Both choices read the incoming prefix. There is no fresh issue while the
   oldest pending control is selected; young decode updates do not emit a
   cache/service event. The output keeps the observed prefix for proof use. *)
Definition lr_selected_round resources prefix state :=
  match lr_snapshot_expand Nat.eq_dec must_access must_join
    (lr_selected_round_word prefix) state with
  | None => None
  | Some (events,after) => Some (observed_step resources None prefix,events,
      lr_control_discard (observed_retired prefix) after)
  end.

Lemma lr_selected_round_word_count prefix :
  lr_snapshot_round_count (lr_selected_round_word prefix) = 1.
Proof. unfold lr_selected_round_word. destruct (observed_retire_enabled prefix); reflexivity. Qed.

Theorem lr_selected_round_publication_commutes prefix state events after :
  lr_snapshot_expand Nat.eq_dec must_access must_join
    (lr_selected_round_word prefix) state = Some (events,after) ->
  exists isolated,
    lr_snapshot_expand Nat.eq_dec must_access must_join (lr_selected_round_word prefix)
      (lr_control_discard (observed_retired prefix) state) = Some (events,isolated) /\
    lr_snapshot_observes isolated (lr_control_discard (observed_retired prefix) after).
Proof.
  unfold lr_selected_round_word. destruct (observed_retire_enabled prefix).
  - cbn [lr_snapshot_expand lr_snapshot_step].
    rewrite lr_control_discard_selected.
    destruct (lr_snapshot_saved state (observed_retired prefix)) as [saved|] eqn:Hsaved;
      [|discriminate].
    intros H; inversion H; subst. eexists. split; [reflexivity|].
    split; [reflexivity|]. intros i. simpl. unfold lr_snapshot_write.
    destruct (Nat.eq_dec i (observed_retired prefix)); reflexivity.
  - cbn [lr_snapshot_expand lr_snapshot_step]. intros H; inversion H; subst.
    eexists. split; [reflexivity|apply lr_snapshot_observes_refl].
Qed.

Theorem lr_selected_round_failure_commutes prefix state :
  lr_snapshot_expand Nat.eq_dec must_access must_join
    (lr_selected_round_word prefix) state = None <->
  lr_snapshot_expand Nat.eq_dec must_access must_join (lr_selected_round_word prefix)
    (lr_control_discard (observed_retired prefix) state) = None.
Proof.
  unfold lr_selected_round_word. destruct (observed_retire_enabled prefix);
    cbn [lr_snapshot_expand lr_snapshot_step].
  - rewrite lr_control_discard_selected. destruct (lr_snapshot_saved state (observed_retired prefix));
      split; intros H; assumption || discriminate.
  - split; intros H; discriminate.
Qed.

Theorem lr_selected_round_admitted resources prefix state :
  observed_wf prefix -> observed_retired prefix < observed_issued prefix ->
  lr_observed_support prefix state ->
  exists next events after,
    lr_selected_round resources prefix state = Some (next,events,after) /\
    observed_wf next /\ lr_fetch_round_count events = 1 /\
    (forall i, i <> observed_retired prefix -> lr_snapshot_saved after i = None).
Proof.
  intros Hwf Hlive Hsupport.
  assert (exists saved, lr_snapshot_saved state (observed_retired prefix) = Some saved) as Hsaved.
  { apply Hsupport. lia. }
  destruct Hsaved as [saved Hsaved].
  unfold lr_selected_round,lr_selected_round_word.
  destruct (observed_retire_enabled prefix); cbn [lr_snapshot_expand lr_snapshot_step];
    try rewrite Hsaved; eexists; eexists; eexists; split; [reflexivity| |reflexivity|];
    split; [apply observed_step_wf; assumption| |apply observed_step_wf; assumption|];
    split; [reflexivity| |reflexivity|]; intros i Hi;
    apply lr_control_discard_other; assumption.
Qed.

Theorem lr_selected_round_not_retired resources prefix state next events after :
  observed_retire_enabled prefix = false ->
  lr_selected_round resources prefix state = Some (next,events,after) ->
  events = [LRFetchIdle] /\
  lr_snapshot_cache after = lr_snapshot_cache state /\
  lr_snapshot_saved after (observed_retired prefix) = lr_snapshot_saved state (observed_retired prefix).
Proof.
  intros Hret. unfold lr_selected_round,lr_selected_round_word. rewrite Hret.
  cbn [lr_snapshot_expand lr_snapshot_step]. intros H; inversion H; subst.
  split; [reflexivity|]. split; [reflexivity|apply lr_control_discard_selected].
Qed.

Theorem lr_selected_round_retired resources prefix state next events after :
  observed_retire_enabled prefix = true ->
  lr_selected_round resources prefix state = Some (next,events,after) ->
  exists saved,
    lr_snapshot_saved state (observed_retired prefix) = Some saved /\
    events = [LRFetchIdle;LRFetchControl saved] /\
    lr_snapshot_cache after = must_join (lr_snapshot_cache state) saved /\
    lr_snapshot_table_empty after.
Proof.
  intros Hret. unfold lr_selected_round,lr_selected_round_word. rewrite Hret.
  cbn [lr_snapshot_expand lr_snapshot_step].
  destruct (lr_snapshot_saved state (observed_retired prefix)) as [saved|] eqn:Hsaved; [|discriminate].
  intros H; inversion H; subst. exists saved. split; [reflexivity|].
  split; [reflexivity|]. split; [reflexivity|]. intros i.
  simpl. unfold lr_snapshot_write. destruct (Nat.eq_dec i (observed_retired prefix)); reflexivity.
Qed.

(* Combine scheduling and cache observations. The isolated scheduler is
   computed from the finite recorded prefix; no supplied phase is an input. *)
Theorem lr_selected_round_isolated_observation resources isolatedResources prefix state
    next events after :
  observed_count_wf prefix -> observed_retired prefix < observed_issued prefix ->
  lr_selected_round resources prefix state = Some (next,events,after) ->
  exists isolated,
    selected_isolate next (observed_retired prefix) =
      observed_step isolatedResources None (selected_isolate prefix (observed_retired prefix)) /\
    lr_snapshot_expand Nat.eq_dec must_access must_join (lr_selected_round_word prefix)
      (lr_control_discard (observed_retired prefix) state) = Some (events,isolated) /\
    lr_snapshot_observes isolated after.
Proof.
  intros Hcount Hlive. unfold lr_selected_round.
  destruct (lr_snapshot_expand Nat.eq_dec must_access must_join (lr_selected_round_word prefix) state)
    as [[emitted final]|] eqn:Hexpand; [|discriminate].
  intros H; inversion H; subst.
  destruct (lr_selected_round_publication_commutes _ _ _ _ Hexpand) as [isolated [Hex Hobs]].
  exists isolated. split; [apply selected_update_before_isolate; assumption|]. auto.
Qed.

(* The first selected control is not pending before its fetch. Publish the
   one access using the same cache-computed classification as the ordinary
   prefix product, then discard. This is an actual computation equality. *)
Theorem lr_initial_control_publishes resources cache :
  let state := lr_snapshot_empty cache in
  exists prefix after,
    lr_prefix_product_step address must_hit must_access must_join resources true observed_empty state =
      Some (prefix,[LRFetch (address 0)],after) /\
    observed_issued prefix = 1 /\ observed_retired prefix = 0 /\
    lr_snapshot_cache (lr_control_discard 0 after) = must_access cache (address 0) /\
    lr_snapshot_saved (lr_control_discard 0 after) 0 = Some (must_access cache (address 0)) /\
    (forall i, i <> 0 -> lr_snapshot_saved (lr_control_discard 0 after) i = None).
Proof.
  simpl. eexists. eexists. split; [reflexivity|].
  split; [reflexivity|]. split; [reflexivity|]. split; [reflexivity|].
  split; [reflexivity|]. intros i Hi. apply lr_control_discard_other. assumption.
Qed.

(* A finite semantic driver, not the invariant consumer. Its fuel will be
   the phase rank computed from the prefix (at most four rounds). *)
Fixpoint lr_selected_run resources selected fuel prefix state :=
  match selected_status_at prefix selected with
  | SelectedDone => Some (prefix,[],state)
  | SelectedAbsent => None
  | SelectedPending _ =>
      if Nat.eqb (observed_retired prefix) selected then
        match fuel with
        | 0 => None
        | S rest => match lr_selected_round resources prefix state with
          | None => None
          | Some (next,events,middle) =>
              match lr_selected_run resources selected rest next middle with
              | None => None
              | Some (final,later,after) => Some (final,events++later,after)
              end
          end
        end
      else None
  end.

Lemma lr_selected_retire_done resources prefix :
  observed_retire_enabled prefix = true ->
  selected_status_at (observed_step resources None prefix) (observed_retired prefix) = SelectedDone.
Proof. intros H. unfold selected_status_at. rewrite selected_retire_after,H. reflexivity. Qed.

Lemma lr_selected_no_retire_pending resources prefix :
  observed_retired prefix < observed_issued prefix ->
  observed_retire_enabled prefix = false ->
  exists stage,
    selected_status_at (observed_step resources None prefix) (observed_retired prefix) = SelectedPending stage.
Proof.
  intros Hlive Hret. destruct (selected_issue_exists prefix Hlive) as [issue Hissue].
  unfold selected_status_at. rewrite selected_retire_after,Hret.
  rewrite selected_gate_keeps_issue_history,Hissue.
  destruct (nth_error (observed_decodes (observed_step resources None prefix)) (observed_retired prefix)); eauto.
Qed.

Theorem lr_selected_pending_drain resources selected prefix rounds final :
  selected_drain resources selected prefix rounds final ->
  forall state saved stage,
    selected_status_at prefix selected = SelectedPending stage ->
    lr_snapshot_saved state selected = Some saved ->
    exists after,
      lr_selected_run resources selected rounds prefix state =
        Some (final,repeat LRFetchIdle rounds ++ [LRFetchControl saved],after) /\
      lr_snapshot_cache after = must_join (lr_snapshot_cache state) saved /\
      lr_snapshot_table_empty after.
Proof.
  intros Hdrain. induction Hdrain as [prefix Hdone|prefix phase rounds final Hphase Hselected Hdrain IH];
    intros state saved stage Hstatus Hsaved; [congruence|].
  simpl. rewrite Hphase,Hselected,Nat.eqb_refl.
  assert (Hlive : observed_retired prefix < observed_issued prefix).
  { rewrite Hselected. eapply selected_pending_has_issue; exact Hphase. }
  destruct (observed_retire_enabled prefix) eqn:Hret.
  - pose proof (lr_selected_retire_done resources prefix Hret) as Hdone. rewrite Hselected in Hdone.
    destruct (selected_drain_stops_done _ _ _ _ _ Hdrain Hdone) as [-> ->].
    unfold lr_selected_round,lr_selected_round_word. rewrite Hret,Hselected.
    cbn [lr_snapshot_expand lr_snapshot_step]. rewrite Hsaved. simpl. rewrite Hdone.
    eexists. split; [reflexivity|]. split; [reflexivity|]. intros i.
    simpl. unfold lr_snapshot_write. destruct (Nat.eq_dec i selected); reflexivity.
  - destruct (lr_selected_no_retire_pending resources prefix Hlive Hret) as [nextStage Hnext].
    rewrite Hselected in Hnext.
    assert (Hsavednext : lr_snapshot_saved (lr_control_discard selected state) selected = Some saved).
    { rewrite lr_control_discard_selected. assumption. }
    destruct (IH (lr_control_discard selected state) saved nextStage Hnext Hsavednext)
      as [after [Hrun [Hcache Hempty]]].
    unfold lr_selected_round,lr_selected_round_word. rewrite Hret,Hselected.
    cbn [lr_snapshot_expand lr_snapshot_step]. rewrite Hrun.
    exists after. split; [reflexivity|]. split; assumption.
Qed.

Theorem lr_selected_prefix_completion resources prefix state :
  observed_wf prefix -> observed_tail_pending prefix ->
  observed_retired prefix < observed_issued prefix -> lr_observed_support prefix state ->
  exists stage final saved after,
    selected_status_at prefix (observed_retired prefix) = SelectedPending stage /\
    lr_selected_run resources (observed_retired prefix) (control_stage_rank stage) prefix state =
      Some (final,repeat LRFetchIdle (control_stage_rank stage) ++ [LRFetchControl saved],after) /\
    selected_status_at final (observed_retired prefix) = SelectedDone /\
    observed_round final = observed_round prefix + control_stage_rank stage /\
    lr_snapshot_saved state (observed_retired prefix) = Some saved /\
    lr_snapshot_cache after = must_join (lr_snapshot_cache state) saved /\
    lr_snapshot_table_empty after /\ control_stage_rank stage <= 4.
Proof.
  intros Hwf Htail Hlive Hsupport.
  destruct (selected_prefix_completes resources prefix Hwf Htail Hlive)
    as [stage [final [Hstatus [_ [Hdrain [Hdone [Hround [_ Hrank]]]]]]]].
  assert (exists saved, lr_snapshot_saved state (observed_retired prefix) = Some saved) as Hsaved
    by (apply Hsupport; lia).
  destruct Hsaved as [saved Hsaved].
  destruct (lr_selected_pending_drain _ _ _ _ _ Hdrain state saved stage Hstatus Hsaved)
    as [after [Hrun [Hcache Hempty]]].
  exists stage,final,saved,after. repeat split; assumption.
Qed.

End PrefixControl.

Section GatedService.
Context {Address ConcreteCache Cache : Type}.
Variable concrete_hit : ConcreteCache -> Address -> bool.
Variable concrete_access : ConcreteCache -> Address -> ConcreteCache.
Local Open Scope Q_scope.

(* A gated suffix emits no request. Its ordinary rounds advance the clock;
   its control synchronization changes neither concrete cache nor LR block.
   In particular the pending-period history is not restarted by flushing. *)
Theorem lr_selected_suffix_keeps_history theta rho size rounds (saved : Cache) before after :
  lr_fetch_run concrete_hit concrete_access theta rho size
    (repeat LRFetchIdle rounds ++ [LRFetchControl saved]) before after ->
  lr_fetch_concrete_cache after = lr_fetch_concrete_cache before /\
  lr_service_block (lr_fetch_service after) = lr_service_block (lr_fetch_service before) /\
  lr_service_clock (lr_fetch_service after) ==
    lr_service_clock (lr_fetch_service before) + inject_Z (Z.of_nat rounds).
Proof.
  revert before after. induction rounds as [|rounds IH]; intros before after Hrun.
  - inversion Hrun as [|event rest first middle last Hstep Htail]; subst.
    inversion Hstep; subst. inversion Htail; subst.
    split; [reflexivity|]. split; [reflexivity|].
    change (lr_service_clock (lr_fetch_service after) == lr_service_clock (lr_fetch_service after) + 0).
    ring.
  - inversion Hrun as [|event rest first middle last Hstep Htail]; subst.
    inversion Hstep; subst.
    destruct (IH _ _ Htail) as [Hcache [Hblock Hclock]].
    split; [exact Hcache|]. split; [exact Hblock|].
    rewrite Nat2Z.inj_succ. change (Z.succ (Z.of_nat rounds)) with (Z.of_nat rounds + 1)%Z.
    rewrite inject_Z_plus.
    change (lr_service_clock (lr_fetch_service after) ==
      (lr_service_clock (lr_fetch_service before) + 1) + inject_Z (Z.of_nat rounds)) in Hclock.
    change (lr_service_clock (lr_fetch_service after) ==
      lr_service_clock (lr_fetch_service before) + (inject_Z (Z.of_nat rounds) + 1)).
    lra.
Qed.
End GatedService.

Print Assumptions lr_selected_round_publication_commutes.
Print Assumptions lr_selected_round_isolated_observation.
Print Assumptions lr_initial_control_publishes.
Print Assumptions lr_selected_prefix_completion.
Print Assumptions lr_selected_suffix_keeps_history.
