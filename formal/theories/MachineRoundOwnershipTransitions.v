(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Public preservation of prefix ownership. Await retains the incoming core;
   successful resume publishes one previously prepared logical round. Failed
   or absent transitions provide no preservation/termination conclusion. *)
From Stdlib Require Import List.
From WcetProof Require Import MachineRoundCore MachineBlocking MachineBlockingSoundness
  MachineBlockingPreservation MachineRoundOrdering MachineRoundPrefix MachineRoundOwnership.

Definition machine_round_owned core := exists retired, machine_round_live_interval core retired.

Theorem machine_round_initial_owned model registers entry :
  machine_round_owned (machine_round_initial model registers entry).
Proof. exists 0. apply machine_round_initial_live_interval. Qed.

Theorem machine_begin_preserves_ordered model core state :
  machine_round_ordered core -> machine_begin_round model core = RoundCoreSuccess state ->
  machine_round_ordered (machine_blocking_core state).
Proof.
  intros Hordered Hbegin. destruct state as [after|after].
  - eapply machine_round_begin_preserves_ordering; eauto.
  - unfold machine_begin_round in Hbegin.
    destruct (machine_prepare_round model core) as [prepared|reason]; [|discriminate].
    destruct (machine_round_prepared_request prepared); [|discriminate].
    inversion Hbegin; subst; exact Hordered.
Qed.

Theorem machine_begin_preserves_owned model core state :
  machine_round_ordered core -> machine_round_owned core ->
  machine_begin_round model core = RoundCoreSuccess state ->
  machine_round_owned (machine_blocking_core state).
Proof.
  intros Hordered [retired Hinterval] Hbegin. destruct state as [after|after].
  - destruct (machine_round_begin_completed_preparation _ _ _ Hbegin) as [prepared [service [Hp ->]]].
    exists (retired + length (machine_round_observed_retires prepared)).
    apply machine_round_set_service_live_interval.
    eapply machine_prepare_round_preserves_live_interval; eauto.
  - unfold machine_begin_round in Hbegin.
    destruct (machine_prepare_round model core) as [prepared|reason]; [|discriminate].
    destruct (machine_round_prepared_request prepared); [|discriminate].
    inversion Hbegin; subst. exists retired; exact Hinterval.
Qed.

Theorem machine_resume_preserves_owned model core departure after :
  machine_round_ordered core -> machine_round_owned core ->
  machine_resume_round model core departure = Some after -> machine_round_owned after.
Proof.
  intros Hordered [retired Hinterval] Hresume.
  destruct (machine_round_resume_completed_preparation _ _ _ _ Hresume) as [prepared [service [Hp ->]]].
  exists (retired + length (machine_round_observed_retires prepared)).
  apply machine_round_set_service_live_interval.
  eapply machine_prepare_round_preserves_live_interval; eauto.
Qed.

Theorem machine_transition_preserves_ordered model input before after :
  machine_round_ordered (machine_blocking_core before) ->
  machine_transition model input before = RoundCoreSuccess (Some after) ->
  machine_round_ordered (machine_blocking_core after).
Proof.
  destruct input as [departure|], before as [core|core]; cbn [machine_transition machine_blocking_core];
    intros Hordered; try discriminate.
  - destruct (machine_resume_round model core departure) as [next|] eqn:Hresume; [|discriminate].
    intros H; inversion H; subst. eapply machine_round_resume_preserves_ordering; eauto.
  - destruct (machine_begin_round model core) as [next|reason] eqn:Hbegin; [|discriminate].
    intros H; inversion H; subst. eapply machine_begin_preserves_ordered; eauto.
Qed.

Theorem machine_transition_preserves_owned model input before after :
  machine_round_ordered (machine_blocking_core before) -> machine_round_owned (machine_blocking_core before) ->
  machine_transition model input before = RoundCoreSuccess (Some after) ->
  machine_round_owned (machine_blocking_core after).
Proof.
  destruct input as [departure|], before as [core|core]; cbn [machine_transition machine_blocking_core];
    intros Hordered Howned; try discriminate.
  - destruct (machine_resume_round model core departure) as [next|] eqn:Hresume; [|discriminate].
    intros H; inversion H; subst. eapply machine_resume_preserves_owned; eauto.
  - destruct (machine_begin_round model core) as [next|reason] eqn:Hbegin; [|discriminate].
    intros H; inversion H; subst. eapply machine_begin_preserves_owned; eauto.
Qed.

Theorem machine_admitted_round_preserves_owned model departures history core event final_history after :
  machine_round_ordered core -> machine_round_owned core ->
  machine_admitted_round model departures history core event final_history after ->
  machine_round_ordered after /\ machine_round_owned after.
Proof.
  intros Hordered Howned Hround.
  destruct (machine_admitted_round_executable _ _ _ _ _ _ _ Hround)
    as [Hbegin|[_ [departure [_ Hresume]]]].
  - split; [eapply machine_round_begin_preserves_ordering|eapply machine_begin_preserves_owned with (state:=MachineBoundary after)]; eauto.
  - split; [eapply machine_round_resume_preserves_ordering|eapply machine_resume_preserves_owned]; eauto.
Qed.

Theorem machine_admitted_run_preserves_owned model departures history core events final_history after :
  machine_round_ordered core -> machine_round_owned core ->
  machine_admitted_run model departures history core events final_history after ->
  machine_round_ordered after /\ machine_round_owned after.
Proof.
  intros Hordered Howned Hrun. revert Hordered Howned.
  induction Hrun; intros Hordered Howned; [auto|].
  destruct (machine_admitted_round_preserves_owned _ _ _ _ _ _ _ Hordered Howned H) as [Ho Hw].
  now apply IHHrun.
Qed.

Theorem machine_initial_admitted_run_owned model departures registers entry events final_history after :
  machine_admitted_run model departures nil (machine_round_initial model registers entry)
    events final_history after -> machine_round_ordered after /\ machine_round_owned after.
Proof.
  intros Hrun. eapply machine_admitted_run_preserves_owned; eauto using machine_round_initial_ordered,
    machine_round_initial_owned.
Qed.

Print Assumptions machine_begin_preserves_owned.
Print Assumptions machine_resume_preserves_owned.
Print Assumptions machine_transition_preserves_owned.
Print Assumptions machine_initial_admitted_run_owned.
