(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.

   Cache/event projection of the executable ordinary numeric machine. The
   event word comes from machine_prepare_round itself: one computed access
   or idle, followed by its optional architectural retirement. No compatible
   schedule, hit/miss label, successor or resource mask is supplied.

   Actual miss service is discharged from the generated request history and
   the explicit pending-service/departure model. Retirement is zero-time cache
   synchronization in LRFetchSemantics; its snapshot is retained in the word.
   This projects the declared numeric, non-PC ordinary fragment. It does not
   claim full ISA/CFG/source correspondence or compare two whole schedules. *)
From Stdlib Require Import List Bool Arith ZArith QArith Lia.
From WcetProof Require Import RegisterIdentity CacheLRU LRService LRSemantics
  LRPendingEvents LRDepartureIdentity LRFetchSemantics LRFetchLRU LRRoundHistory
  MachineRoundCore MachineBlocking MachineBlockingSoundness.
Import ListNotations.
Local Open Scope Q_scope.

Definition machine_fetch_event := @lr_fetch_event Z machine_round_cache.
Definition machine_fetch_view core : @lr_fetch_concrete_state machine_round_cache :=
  {| lr_fetch_concrete_cache := round_core_cache core;
     lr_fetch_service := round_core_service core |}.
Definition machine_fetch_access model :=
  cache_concrete_access Z.eq_dec (round_core_model_capacity model) (fun address : Z => address).
Definition machine_fetch_observation (event : machine_round_observation) : machine_fetch_event :=
  match event with
  | RoundFetchObservation occurrence _ => LRFetch (occurrence_address occurrence)
  | RoundRetireObservation _ _ saved => LRFetchRetire saved end.
Definition machine_prepared_fetch_word prepared : list machine_fetch_event :=
  match machine_round_prepared_fetch prepared with
  | None => LRFetchIdle :: map machine_fetch_observation (machine_round_prepared_events prepared)
  | Some _ => map machine_fetch_observation (machine_round_prepared_events prepared) end.

(* Only successful transitions use this projection in the theorems below.
   The empty failure image supplies no semantic transition or acceptance. *)
Definition machine_fetch_word model core :=
  match machine_prepare_round model core with
  | RoundCoreSuccess prepared => machine_prepared_fetch_word prepared
  | RoundCoreUnknown _ => [] end.
Definition machine_fetch_actual_run model (events : list machine_fetch_event) before after :=
  lr_fetch_run (@cache_hit Z Z) (machine_fetch_access model)
    (round_core_model_theta model) (round_core_model_rho model) (round_core_model_request_size model)
    events (machine_fetch_view before) (machine_fetch_view after).

Lemma machine_fetch_retirement_suffix model suffix state :
  Forall machine_round_retirement_event suffix ->
  lr_fetch_run (@cache_hit Z Z) (machine_fetch_access model)
    (round_core_model_theta model) (round_core_model_rho model) (round_core_model_request_size model)
    (map machine_fetch_observation suffix) state state.
Proof.
  intros Hsuffix; induction Hsuffix; simpl; [constructor|].
  destruct x; [contradiction|]. econstructor; [apply lr_fetch_retire_step|exact IHHsuffix].
Qed.

Lemma machine_fetch_retirement_rounds suffix :
  Forall machine_round_retirement_event suffix ->
  lr_fetch_round_count (map machine_fetch_observation suffix) = 0%nat.
Proof. intros H; induction H; simpl; [reflexivity|]. destruct x; [contradiction|exact IHForall]. Qed.

Theorem machine_prepared_fetch_one_round model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  lr_fetch_round_count (machine_prepared_fetch_word prepared) = 1%nat.
Proof.
  intros Hprepare. destruct (machine_prepare_cache_view _ _ _ Hprepare)
    as [suffix [Hretire [Hlength Hview]]].
  unfold machine_prepared_fetch_word.
  destruct (machine_round_prepared_fetch prepared) as [[occurrence hit]|].
  - destruct Hview as [Hevents _]. rewrite Hevents; simpl.
    rewrite machine_fetch_retirement_rounds by assumption. reflexivity.
  - destruct Hview as [Hevents _]. rewrite Hevents; simpl.
    rewrite machine_fetch_retirement_rounds by assumption. reflexivity.
Qed.

(* Local factoring lemma. The public tick/resume theorems below derive the
   cache equality and the appropriate service branch from the executable
   transition, rather than accepting them as certificate computations. *)
Lemma machine_prepared_fetch_run model core prepared after :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  round_core_cache after = round_core_cache (machine_round_prepared_after prepared) ->
  (match machine_round_prepared_request prepared with
   | None => round_core_service after = machine_round_tick (round_core_service core)
   | Some _ => lr_service_step (round_core_model_theta model) (round_core_model_rho model)
       (LRServiceRequest (round_core_model_request_size model))
       (round_core_service core) (round_core_service after) end) ->
  machine_fetch_actual_run model (machine_prepared_fetch_word prepared) core after.
Proof.
  intros Hprepare Hcache Hservice.
  destruct (machine_prepare_cache_view _ _ _ Hprepare) as [suffix [Hretire [Hlength Hview]]].
  unfold machine_fetch_actual_run,machine_prepared_fetch_word.
  destruct (machine_round_prepared_fetch prepared) as [[occurrence hit]|].
  - destruct Hview as [Hevents [Hhit [Haccess Hrequest]]].
    rewrite Hevents; simpl. rewrite Hrequest in Hservice.
    eapply lr_fetch_run_cons with (middle := machine_fetch_view after).
    + unfold machine_fetch_view. rewrite Hcache,Haccess.
      destruct hit.
      * rewrite Hservice. apply lr_fetch_hit_step. symmetry; exact Hhit.
      * apply lr_fetch_miss_step; [symmetry; exact Hhit|exact Hservice].
    + apply machine_fetch_retirement_suffix; exact Hretire.
  - destruct Hview as [Hevents [Hrequest Hsame]].
    rewrite Hevents; simpl. rewrite Hrequest in Hservice.
    eapply lr_fetch_run_cons with (middle := machine_fetch_view after).
    + unfold machine_fetch_view. rewrite Hcache,Hsame,Hservice. apply lr_fetch_idle_step.
    + apply machine_fetch_retirement_suffix; exact Hretire.
Qed.

Theorem machine_tick_fetch_projection model core after :
  machine_begin_round model core = RoundCoreSuccess (MachineBoundary after) ->
  machine_fetch_actual_run model (machine_fetch_word model core) core after /\
  lr_fetch_round_count (machine_fetch_word model core) = 1%nat /\
  round_core_service after = machine_round_tick (round_core_service core) /\
  round_core_next_request after = round_core_next_request core.
Proof.
  unfold machine_begin_round.
  destruct (machine_prepare_round model core) as [prepared|reason] eqn:Hprepare; [|discriminate].
  destruct (machine_round_prepared_request prepared) as [request|] eqn:Hrequest; [discriminate|].
  intros H; inversion H; subst after.
  unfold machine_fetch_word; rewrite Hprepare.
  pose proof (machine_prepare_round_before _ _ _ Hprepare) as Hbefore.
  split.
  - apply machine_prepared_fetch_run with (prepared := prepared); [exact Hprepare|reflexivity|].
    rewrite Hrequest. simpl; now rewrite Hbefore.
  - split; [eapply machine_prepared_fetch_one_round; exact Hprepare|].
    split; [simpl; now rewrite Hbefore|].
    exact (machine_prepare_round_no_request_counter model core prepared Hprepare Hrequest).
Qed.

Theorem machine_resume_fetch_projection model core departure after :
  machine_resume_round model core departure = Some after ->
  lr_service_step (round_core_model_theta model) (round_core_model_rho model)
    (LRServiceRequest (round_core_model_request_size model))
    (round_core_service core) (round_core_service after) ->
  machine_fetch_actual_run model (machine_fetch_word model core) core after /\
  lr_fetch_round_count (machine_fetch_word model core) = 1%nat /\
  machine_begin_round model core = RoundCoreSuccess (MachineAwait core).
Proof.
  intros Hresume Hservice.
  destruct (machine_resume_derived _ _ _ _ Hresume)
    as [prepared [request [Hprepare [Hrequest [Hid [Htime Hafter]]]]]].
  unfold machine_fetch_word; rewrite Hprepare.
  split.
  - apply machine_prepared_fetch_run with (prepared := prepared); [exact Hprepare| |].
    + rewrite Hafter; reflexivity.
    + rewrite Hrequest; exact Hservice.
  - split; [eapply machine_prepared_fetch_one_round; exact Hprepare|].
    eapply machine_begin_miss; eauto.
Qed.

Theorem machine_generated_resume_fetch_projection model departures history core departure after :
  0 <= round_core_model_theta model -> 0 < round_core_model_rho model ->
  0 < round_core_model_request_size model ->
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  machine_history_wf model departures history core ->
  machine_pending_contract model departures history core ->
  In departure (departures (lr_departure_time departure)) ->
  machine_resume_round model core departure = Some after ->
  machine_fetch_actual_run model (machine_fetch_word model core) core after /\
  machine_history_wf model departures (history ++ [machine_core_request model core]) after.
Proof.
  intros Htheta Hrate Hsize Hdepart Hunique Hhistory Hpending Hin Hresume.
  destruct (machine_resume_derived _ _ _ _ Hresume) as [prepared [request [Hprepare _]]].
  destruct (machine_generated_resume_sound model departures history core prepared departure after
    Htheta Hrate Hsize Hdepart Hunique Hhistory Hpending Hprepare Hin Hresume) as [Hstep Hafter].
  split; [exact (proj1 (machine_resume_fetch_projection _ _ _ _ Hresume Hstep))|exact Hafter].
Qed.

Lemma machine_fetch_run_app model first second before middle after :
  machine_fetch_actual_run model first before middle ->
  machine_fetch_actual_run model second middle after ->
  machine_fetch_actual_run model (first ++ second) before after.
Proof.
  unfold machine_fetch_actual_run. intros Hfirst Hsecond.
  induction Hfirst; simpl; [exact Hsecond|econstructor; eauto].
Qed.

(* A proof-only projection of completed rounds of the SAME executable
   machine. Each miss is begin/Await/resume, as derived above. History and
   service hypotheses are not executable fields or a supplied future trace. *)
Inductive machine_fetch_execution model departures :
    list lr_pending_request -> machine_round_core -> list (option lr_departure_event) ->
    list lr_pending_request -> machine_round_core -> list machine_fetch_event -> Prop :=
| machine_fetch_execution_nil history core :
    machine_fetch_execution model departures history core [] history core []
| machine_fetch_execution_tick history core middle inputs finalHistory after events :
    machine_begin_round model core = RoundCoreSuccess (MachineBoundary middle) ->
    machine_fetch_execution model departures history middle inputs finalHistory after events ->
    machine_fetch_execution model departures history core (None :: inputs) finalHistory after
      (machine_fetch_word model core ++ events)
| machine_fetch_execution_resume history core departure middle inputs finalHistory after events :
    machine_pending_contract model departures history core ->
    In departure (departures (lr_departure_time departure)) ->
    machine_resume_round model core departure = Some middle ->
    machine_fetch_execution model departures (history ++ [machine_core_request model core])
      middle inputs finalHistory after events ->
    machine_fetch_execution model departures history core (Some departure :: inputs) finalHistory after
      (machine_fetch_word model core ++ events).

Theorem machine_fetch_execution_projects model departures history before inputs finalHistory after events :
  0 <= round_core_model_theta model -> 0 < round_core_model_rho model ->
  0 < round_core_model_request_size model ->
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  machine_fetch_execution model departures history before inputs finalHistory after events ->
  machine_history_wf model departures history before ->
  machine_fetch_actual_run model events before after /\
  machine_history_wf model departures finalHistory after.
Proof.
  intros Htheta Hrate Hsize Hcoherent Hunique Hrun.
  induction Hrun; intros Hhistory.
  - split; [constructor|exact Hhistory].
  - destruct (machine_tick_fetch_projection _ _ _ H) as [Hfetch [Hcount [Hservice Hnext]]].
    assert (Hmiddle : machine_history_wf model departures history middle) by
      (eapply machine_history_tick; eauto).
    destruct (IHHrun Hmiddle) as [Hrest Hafter]. split; [eapply machine_fetch_run_app; eauto|exact Hafter].
  - destruct (machine_generated_resume_fetch_projection model departures history core departure middle
      Htheta Hrate Hsize Hcoherent Hunique Hhistory H H0 H1) as [Hfetch Hmiddle].
    destruct (IHHrun Hmiddle) as [Hrest Hafter]. split; [eapply machine_fetch_run_app; eauto|exact Hafter].
Qed.

(* The existing coordinated must-cache and joint clock/envelope argument now
   applies to the event word generated by these executable machine rounds.
   This shadow follows the actual generated word; a separately scheduled
   abstract machine still needs its own observation-alignment theorem. *)
Theorem machine_generated_execution_cache_timing model departures history before inputs
    finalHistory after events charge shadow :
  0 <= round_core_model_theta model -> 0 < round_core_model_rho model ->
  0 < round_core_model_request_size model ->
  1 <= charge ->
  round_core_model_theta model + round_core_model_request_size model / round_core_model_rho model <= charge ->
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  machine_fetch_execution model departures history before inputs finalHistory after events ->
  machine_history_wf model departures history before ->
  lr_lru_covers (round_core_model_theta model) (round_core_model_rho model)
    shadow (machine_fetch_view before) ->
  lr_lru_covers (round_core_model_theta model) (round_core_model_rho model)
    (lr_lru_shadow_run Z.eq_dec Z.eq_dec (round_core_model_capacity model)
      (fun address : Z => address) charge events shadow) (machine_fetch_view after).
Proof.
  intros Htheta Hrate Hsize Hcharge Hcapacity Hdepart Hunique Hrun Hhistory Hinitial.
  destruct (machine_fetch_execution_projects model departures history before inputs finalHistory after events
    Htheta Hrate Hsize Hdepart Hunique Hrun Hhistory) as [Hfetch _].
  eapply lr_lru_run_sound with (upperSize := round_core_model_request_size model);
    try eassumption; apply Qle_refl.
Qed.

Print Assumptions machine_tick_fetch_projection.
Print Assumptions machine_generated_resume_fetch_projection.
Print Assumptions machine_fetch_execution_projects.
Print Assumptions machine_generated_execution_cache_timing.
