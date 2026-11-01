(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.

   The executable blocking interface for MachineRoundCore. All ordinary stage
   decisions and cache effects come from machine_prepare_round. A fresh miss
   suspends that round at its incoming core with a request containing no finish. No
   further logical round can start until a matching actual departure resumes
   it. Publication uses the original incoming clock and service block.

   Histories below are proof arguments, not fields of the executable machine.
   Pending service is an independent model premise; the computed transition
   never reads an assumed WCET, supplied successor, or compatible schedule.
   This ordinary numeric fragment is not yet the complete machine/consumer. *)
From Stdlib Require Import List Bool Arith QArith Qminmax Lqa Lia.
From WcetProof Require Import LRService LRSemantics LRPendingEvents
  LRPendingOwnership LRPendingStreams LRDepartureIdentity LRStreamRecurrence
  LRRoundHistory MachineRoundCore.
Import ListNotations.
Local Open Scope Q_scope.

Definition machine_round_tick service : lr_service_state :=
  {| lr_service_clock := lr_service_clock service + 1;
     lr_service_block := lr_service_block service |}.

Inductive machine_blocking_state :=
| MachineBoundary (core : machine_round_core)
| MachineAwait (core : machine_round_core).

Definition machine_begin_round model core : machine_round_result machine_blocking_state :=
  match machine_prepare_round model core with
  | RoundCoreUnknown reason => RoundCoreUnknown reason
  | RoundCoreSuccess prepared =>
      match machine_round_prepared_request prepared with
      | Some _ => RoundCoreSuccess (MachineAwait core)
      | None => RoundCoreSuccess (MachineBoundary
          (machine_round_set_service (machine_round_prepared_after prepared)
            (machine_round_tick (round_core_service (machine_round_prepared_before prepared)))))
      end
  end.

Definition machine_resume_prepared model prepared departure : option machine_round_core :=
  match machine_round_prepared_request prepared with
  | None => None
  | Some request =>
      if Nat.eqb (lr_departure_id departure) (lr_pending_id request) &&
         Qle_bool (lr_pending_arrival request) (lr_departure_time departure)
      then Some (machine_round_set_service (machine_round_prepared_after prepared)
        (lr_round_after (round_core_model_rho model)
          (round_core_service (machine_round_prepared_before prepared)) request departure))
      else None
  end.

(* An awaiting state retains only its incoming core. Resume recomputes the
   deterministic plan from that core and the independent model. Even an
   arbitrary well-formed awaiting annotation cannot supply an authoritative
   successor or a forged cache/register publication. Recalculation is pure;
   only the returned boundary publishes the cache and architectural effects. *)
Definition machine_resume_round model core departure : option machine_round_core :=
  match machine_prepare_round model core with
  | RoundCoreUnknown _ => None
  | RoundCoreSuccess prepared => machine_resume_prepared model prepared departure
  end.

(* None as a result means there is no transition for this input. It is not
   an executable self-loop while waiting: no logical round or clock is spent
   polling. Pending completion is derived separately from the service model. *)
Definition machine_transition model (input : option lr_departure_event) state :
    machine_round_result (option machine_blocking_state) :=
  match input,state with
  | None,MachineBoundary core =>
      match machine_begin_round model core with
      | RoundCoreUnknown reason => RoundCoreUnknown reason
      | RoundCoreSuccess next => RoundCoreSuccess (Some next)
      end
  | Some departure,MachineAwait core =>
      match machine_resume_round model core departure with
      | None => RoundCoreSuccess None
      | Some after => RoundCoreSuccess (Some (MachineBoundary after))
      end
  | _,_ => RoundCoreSuccess None
  end.

Theorem machine_pending_has_no_fresh_round model core :
  machine_transition model None (MachineAwait core) = RoundCoreSuccess None.
Proof. reflexivity. Qed.

Theorem machine_boundary_has_no_departure_step model core departure :
  machine_transition model (Some departure) (MachineBoundary core) = RoundCoreSuccess None.
Proof. reflexivity. Qed.

Theorem machine_begin_miss model core prepared request :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_prepared_request prepared = Some request ->
  machine_begin_round model core = RoundCoreSuccess (MachineAwait core).
Proof. intros Hprepare Hrequest. unfold machine_begin_round; now rewrite Hprepare,Hrequest. Qed.

Theorem machine_begin_tick model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_prepared_request prepared = None ->
  machine_begin_round model core = RoundCoreSuccess (MachineBoundary
    (machine_round_set_service (machine_round_prepared_after prepared)
      (machine_round_tick (round_core_service (machine_round_prepared_before prepared))))).
Proof. intros Hprepare Hrequest. unfold machine_begin_round; now rewrite Hprepare,Hrequest. Qed.

Theorem machine_resume_prepared_departure model prepared request departure :
  machine_round_prepared_request prepared = Some request ->
  lr_departure_id departure = lr_pending_id request ->
  lr_pending_arrival request <= lr_departure_time departure ->
  machine_resume_prepared model prepared departure = Some
    (machine_round_set_service (machine_round_prepared_after prepared)
      (lr_round_after (round_core_model_rho model)
        (round_core_service (machine_round_prepared_before prepared)) request departure)).
Proof.
  intros Hrequest Hid Htime. unfold machine_resume_prepared; rewrite Hrequest,Hid,Nat.eqb_refl.
  apply Qle_bool_iff in Htime; now rewrite Htime.
Qed.

Theorem machine_resume_prepared_checked model prepared departure after :
  machine_resume_prepared model prepared departure = Some after ->
  exists request, machine_round_prepared_request prepared = Some request /\
    lr_departure_id departure = lr_pending_id request /\
    lr_pending_arrival request <= lr_departure_time departure /\
    after = machine_round_set_service (machine_round_prepared_after prepared)
      (lr_round_after (round_core_model_rho model)
        (round_core_service (machine_round_prepared_before prepared)) request departure).
Proof.
  unfold machine_resume_prepared. destruct (machine_round_prepared_request prepared) as [request|] eqn:Hrequest;
    [|discriminate]. destruct (_ && _) eqn:Hcheck; [|discriminate].
  apply andb_true_iff in Hcheck as [Hid Htime]. apply Nat.eqb_eq in Hid. apply Qle_bool_iff in Htime.
  intros H; inversion H; subst. exists request; repeat split; assumption || reflexivity.
Qed.

Theorem machine_resume_prepared_clock model prepared departure after :
  machine_resume_prepared model prepared departure = Some after ->
  lr_service_clock (round_core_service after) =
    Qmax (lr_service_clock (round_core_service (machine_round_prepared_before prepared)) + 1)
      (lr_departure_time departure).
Proof. intros H. destruct (machine_resume_prepared_checked _ _ _ _ H) as [request [_ [_ [_ ->]]]]. reflexivity. Qed.

Theorem machine_resume_prepared_slots model prepared departure after :
  machine_resume_prepared model prepared departure = Some after ->
  round_core_slots after = round_core_slots (machine_round_prepared_after prepared) /\
  round_core_registers after = round_core_registers (machine_round_prepared_after prepared) /\
  round_core_cache after = round_core_cache (machine_round_prepared_after prepared) /\
  round_core_next_issue after = round_core_next_issue (machine_round_prepared_after prepared) /\
  round_core_next_request after = round_core_next_request (machine_round_prepared_after prepared).
Proof.
  intros H. destruct (machine_resume_prepared_checked _ _ _ _ H) as [request [_ [_ [_ ->]]]].
  repeat split; reflexivity.
Qed.

Theorem machine_prepared_clock_strict model prepared departure after :
  machine_resume_prepared model prepared departure = Some after ->
  lr_service_clock (round_core_service (machine_round_prepared_before prepared)) <
    lr_service_clock (round_core_service after).
Proof.
  intros H. rewrite (machine_resume_prepared_clock _ _ _ _ H).
  pose proof (Q.le_max_l
    (lr_service_clock (round_core_service (machine_round_prepared_before prepared)) + 1)
    (lr_departure_time departure)). lra.
Qed.

Theorem machine_resume_derived model core departure after :
  machine_resume_round model core departure = Some after ->
  exists prepared request,
    machine_prepare_round model core = RoundCoreSuccess prepared /\
    machine_round_prepared_request prepared = Some request /\
    lr_departure_id departure = lr_pending_id request /\
    lr_pending_arrival request <= lr_departure_time departure /\
    after = machine_round_set_service (machine_round_prepared_after prepared)
      (lr_round_after (round_core_model_rho model)
        (round_core_service (machine_round_prepared_before prepared)) request departure).
Proof.
  unfold machine_resume_round. destruct (machine_prepare_round model core) as [prepared|reason] eqn:Hprepare;
    [|discriminate]. intros Hresume.
  destruct (machine_resume_prepared_checked _ _ _ _ Hresume) as [request [Hrequest [Hid [Htime Hafter]]]].
  exists prepared,request. repeat split; assumption || reflexivity.
Qed.

Theorem machine_resume_generated model core prepared request departure :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_prepared_request prepared = Some request ->
  lr_departure_id departure = lr_pending_id request ->
  lr_pending_arrival request <= lr_departure_time departure ->
  machine_resume_round model core departure = Some
    (machine_round_set_service (machine_round_prepared_after prepared)
      (lr_round_after (round_core_model_rho model)
        (round_core_service (machine_round_prepared_before prepared)) request departure)).
Proof.
  intros Hprepare Hrequest Hid Htime. unfold machine_resume_round; rewrite Hprepare.
  now apply machine_resume_prepared_departure.
Qed.

Print Assumptions machine_pending_has_no_fresh_round.
Print Assumptions machine_resume_prepared_checked.
Print Assumptions machine_resume_prepared_clock.
Print Assumptions machine_resume_prepared_slots.
Print Assumptions machine_resume_derived.
