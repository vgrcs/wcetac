(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Operational common-clock translation for the numeric blocking core.
   All decisions and architectural/cache publications are recomputed. Rational
   observations use Qeq rather than equality of fraction representations.
   This is a local transition result; transport of the external pending-service
   trace and abstract annotation occurrence renaming are separate obligations. *)
From Stdlib Require Import List Bool Arith QArith Qminmax Lqa.
From WcetProof Require Import LRService LRSemantics LRPendingEvents LRRoundHistory
  LRNormalization LRHistoryNormalization MachineRoundCore MachineBlocking
  MachineClockNormalization.
Local Open Scope Q_scope.

Definition machine_prepared_normalize origin prepared :=
  MachineRoundPrepared
    (machine_clock_normalize origin (machine_round_prepared_before prepared))
    (machine_clock_normalize origin (machine_round_prepared_after prepared))
    (option_map (lr_request_shift (-origin)) (machine_round_prepared_request prepared))
    (machine_round_prepared_events prepared).

Lemma machine_normalize_advance model core origin chosen index slot :
  machine_round_advance_slot model (machine_clock_normalize origin core) chosen index slot =
  machine_round_advance_slot model core chosen index slot.
Proof. reflexivity. Qed.
Lemma machine_normalize_issue model core origin :
  machine_round_prepare_issue model (machine_clock_normalize origin core) =
  machine_round_prepare_issue model core.
Proof. reflexivity. Qed.
Lemma machine_normalize_publication model core origin chosen issue first second third retirement :
  machine_round_publish_preparation model (machine_clock_normalize origin core)
    chosen issue first second third retirement =
  machine_prepared_normalize origin
    (machine_round_publish_preparation model core chosen issue first second third retirement).
Proof.
  unfold machine_round_publish_preparation,machine_prepared_normalize.
  destruct (machine_round_issue_occurrence issue); [destruct (machine_round_issue_hit issue)|];
    reflexivity.
Qed.
Theorem machine_normalize_preparation model core origin prepared :
  origin <= lr_service_clock (round_core_service core) ->
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_prepare_round model (machine_clock_normalize origin core) =
    RoundCoreSuccess (machine_prepared_normalize origin prepared).
Proof.
  intros Horigin Hprepare. unfold machine_prepare_round in Hprepare |- *.
  destruct (machine_round_model_admitted model) eqn:Hmodel; [|discriminate].
  destruct (machine_round_core_admitted model core) eqn:Hcore; [|discriminate].
  rewrite (machine_clock_normalize_admitted _ _ _ Hcore Horigin).
  unfold machine_round_prepare_valid in Hprepare |- *.
  cbn [machine_clock_normalize machine_round_set_service round_core_slots
    round_core_cache round_core_fetch_pc].
  change (match (match machine_round_reuse_index (round_core_slots core) with
    | Some _ => machine_round_prepare_issue model (machine_clock_normalize origin core)
    | None => RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
        (round_core_cache core) (round_core_fetch_pc core)) end) with
    | RoundCoreUnknown reason => RoundCoreUnknown reason
    | RoundCoreSuccess issue =>
      match machine_round_advance_slot model (machine_clock_normalize origin core)
        (machine_round_decode_index (round_core_slots core)) 0%nat (round_core_slot0 (round_core_slots core)) with
      | RoundCoreUnknown reason => RoundCoreUnknown reason
      | RoundCoreSuccess first =>
        match machine_round_advance_slot model (machine_clock_normalize origin core)
          (machine_round_decode_index (round_core_slots core)) 1%nat (round_core_slot1 (round_core_slots core)) with
        | RoundCoreUnknown reason => RoundCoreUnknown reason
        | RoundCoreSuccess second =>
          match machine_round_advance_slot model (machine_clock_normalize origin core)
            (machine_round_decode_index (round_core_slots core)) 2%nat (round_core_slot2 (round_core_slots core)) with
          | RoundCoreUnknown reason => RoundCoreUnknown reason
          | RoundCoreSuccess third =>
            match machine_round_retirements first second third with
            | nil => RoundCoreSuccess (machine_round_publish_preparation model
                (machine_clock_normalize origin core) (machine_round_reuse_index (round_core_slots core))
                issue first second third None)
            | cons retired nil => RoundCoreSuccess (machine_round_publish_preparation model
                (machine_clock_normalize origin core) (machine_round_reuse_index (round_core_slots core))
                issue first second third (Some retired))
            | _ => RoundCoreUnknown RoundSimultaneousRetirement end end end end end = RoundCoreSuccess (machine_prepared_normalize origin prepared)).
  rewrite machine_normalize_issue,!machine_normalize_advance.
  destruct (match machine_round_reuse_index (round_core_slots core) with
    | Some _ => machine_round_prepare_issue model core
    | None => RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
        (round_core_cache core) (round_core_fetch_pc core)) end) as [issue|]; [|discriminate].
  destruct (machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
    0%nat (round_core_slot0 (round_core_slots core))) as [first|]; [|discriminate].
  destruct (machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
    1%nat (round_core_slot1 (round_core_slots core))) as [second|]; [|discriminate].
  destruct (machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
    2%nat (round_core_slot2 (round_core_slots core))) as [third|]; [|discriminate].
  destruct (machine_round_retirements first second third) as [|retired [|other rest]];
    try discriminate; inversion Hprepare; subst; apply f_equal; apply machine_normalize_publication.
Qed.

Definition machine_core_observationally_equal first second :=
  first = machine_round_set_service second (round_core_service first) /\
  lr_state_equiv (round_core_service first) (round_core_service second).

Lemma machine_core_observationally_equal_refl core : machine_core_observationally_equal core core.
Proof. destruct core; split; [reflexivity|]. repeat split; reflexivity. Qed.
Lemma machine_set_service_observationally_equal core first second :
  lr_state_equiv first second ->
  machine_core_observationally_equal (machine_round_set_service core first)
    (machine_round_set_service core second).
Proof. intro H; split; [reflexivity|exact H]. Qed.

Inductive machine_blocking_observationally_equal : machine_blocking_state -> machine_blocking_state -> Prop :=
| machine_boundary_observationally_equal first second :
    machine_core_observationally_equal first second ->
    machine_blocking_observationally_equal (MachineBoundary first) (MachineBoundary second)
| machine_await_observationally_equal first second :
    machine_core_observationally_equal first second ->
    machine_blocking_observationally_equal (MachineAwait first) (MachineAwait second).
Definition machine_blocking_normalize origin state := match state with
| MachineBoundary core => MachineBoundary (machine_clock_normalize origin core)
| MachineAwait core => MachineAwait (machine_clock_normalize origin core) end.

Theorem machine_normalize_begin model core origin after :
  origin <= lr_service_clock (round_core_service core) ->
  machine_begin_round model core = RoundCoreSuccess after ->
  exists normalized,
    machine_begin_round model (machine_clock_normalize origin core) = RoundCoreSuccess normalized /\
    machine_blocking_observationally_equal normalized (machine_blocking_normalize origin after).
Proof.
  intros Horigin Hbegin; unfold machine_begin_round in Hbegin |- *.
  destruct (machine_prepare_round model core) as [prepared|reason] eqn:Hprepare; [|discriminate].
  rewrite (machine_normalize_preparation _ _ _ _ Horigin Hprepare).
  cbn [machine_prepared_normalize machine_round_prepared_request option_map
    machine_round_prepared_after machine_round_prepared_before].
  destruct (machine_round_prepared_request prepared); inversion Hbegin; subst after.
  - eexists; split; [reflexivity|]. constructor; apply machine_core_observationally_equal_refl.
  - eexists; split; [reflexivity|]. constructor.
    change (machine_core_observationally_equal
      (machine_round_set_service (machine_round_prepared_after prepared)
        (machine_round_tick (lr_state_shift (-origin)
          (round_core_service (machine_round_prepared_before prepared)))))
      (machine_round_set_service (machine_round_prepared_after prepared)
        (lr_state_shift (-origin) (machine_round_tick
          (round_core_service (machine_round_prepared_before prepared)))))).
    apply machine_set_service_observationally_equal,machine_clock_normalize_tick.
Qed.

Theorem machine_normalize_resume model core origin departure after :
  origin <= lr_service_clock (round_core_service core) ->
  machine_resume_round model core departure = Some after ->
  exists normalized,
    machine_resume_round model (machine_clock_normalize origin core)
      (lr_departure_shift (-origin) departure) = Some normalized /\
    machine_core_observationally_equal normalized (machine_clock_normalize origin after).
Proof.
  intros Horigin Hresume; unfold machine_resume_round in Hresume |- *.
  destruct (machine_prepare_round model core) as [prepared|reason] eqn:Hprepare; [|discriminate].
  rewrite (machine_normalize_preparation _ _ _ _ Horigin Hprepare).
  destruct (machine_resume_prepared_checked _ _ _ _ Hresume)
    as [request [Hrequest [Hid [Htime ->]]]].
  assert (HshiftRequest : machine_round_prepared_request (machine_prepared_normalize origin prepared) =
    Some (lr_request_shift (-origin) request)).
  { cbn [machine_prepared_normalize machine_round_prepared_request]; now rewrite Hrequest. }
  rewrite (machine_resume_prepared_departure _ _ _ _ HshiftRequest).
  - eexists; split; [reflexivity|].
    change (machine_core_observationally_equal
      (machine_round_set_service (machine_round_prepared_after prepared)
        (lr_round_after (round_core_model_rho model)
          (lr_state_shift (-origin) (round_core_service (machine_round_prepared_before prepared)))
          (lr_request_shift (-origin) request) (lr_departure_shift (-origin) departure)))
      (machine_round_set_service (machine_round_prepared_after prepared)
        (lr_state_shift (-origin) (lr_round_after (round_core_model_rho model)
          (round_core_service (machine_round_prepared_before prepared)) request departure)))).
    apply machine_set_service_observationally_equal,machine_clock_normalize_departure.
  - exact Hid.
  - change (lr_pending_arrival request + -origin <= lr_departure_time departure + -origin). lra.
Qed.

Print Assumptions machine_normalize_preparation.
Print Assumptions machine_normalize_begin.
Print Assumptions machine_normalize_resume.

Theorem machine_normalize_transition model input before after origin :
  (match before with MachineBoundary core | MachineAwait core =>
    origin <= lr_service_clock (round_core_service core) end) ->
  machine_transition model input before = RoundCoreSuccess (Some after) ->
  exists normalized,
    machine_transition model (option_map (lr_departure_shift (-origin)) input)
      (machine_blocking_normalize origin before) = RoundCoreSuccess (Some normalized) /\
    machine_blocking_observationally_equal normalized (machine_blocking_normalize origin after).
Proof.
  destruct input as [departure|],before as [core|core];
    cbn [machine_transition machine_blocking_normalize option_map];
    intros Horigin Hstep; try discriminate.
  - destruct (machine_resume_round model core departure) as [next|] eqn:Hresume; [|discriminate].
    inversion Hstep; subst after.
    destruct (machine_normalize_resume _ _ _ _ _ Horigin Hresume) as [normalized [Hrun Hequiv]].
    rewrite Hrun; exists (MachineBoundary normalized); split; [reflexivity|now constructor].
  - destruct (machine_begin_round model core) as [next|] eqn:Hbegin; [|discriminate].
    inversion Hstep; subst after.
    destruct (machine_normalize_begin _ _ _ _ Horigin Hbegin) as [normalized [Hrun Hequiv]].
    rewrite Hrun; exists normalized; split; [reflexivity|exact Hequiv].
Qed.

Theorem machine_core_observation_preserves_elapsed origin before after normalized :
  machine_core_observationally_equal normalized (machine_clock_normalize origin after) ->
  lr_service_clock (round_core_service normalized) -
    lr_service_clock (round_core_service (machine_clock_normalize origin before)) ==
  lr_service_clock (round_core_service after) - lr_service_clock (round_core_service before).
Proof.
  intros [_ [Hclock _]]. rewrite Hclock. apply machine_clock_normalize_elapsed.
Qed.

Print Assumptions machine_normalize_transition.
