(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Same-case containment for the numeric collecting round and its independent
   bounded local-memory clock.  The old service field in machine_round_core
   is used only by the reused structural preparation representation.  It is
   ignored by the interpretation and by every clock calculation here: no LR
   recurrence, history bound, or LR service assumption is used.

   All stage updates occur in one completed round.  A miss costs max(1,D),
   not the sum of overlapping stage costs and not an opcode timing constant.
   Proofs quantify over all represented incoming states, with no reachability
   or producer-origin premise. *)
From Stdlib Require Import List Bool QArith Qminmax Lqa.
From WcetProof Require Import MachineRoundCore CollectingSlots CollectingRound
  LocalRoundTiming.
Import ListNotations.
Local Open Scope Q_scope.
Set Implicit Arguments.

Definition collecting_timed_state := (collecting_core * Q)%type.
Definition machine_local_timed_state := (machine_round_core * Q)%type.

Definition collecting_timed_gamma (abstract : collecting_timed_state)
    (concrete : machine_local_timed_state) : Prop :=
  collecting_core_gamma (fst abstract) (fst concrete) /\ snd concrete <= snd abstract.

Fixpoint collecting_observes_fetch (events : list machine_round_observation) : bool :=
  match events with
  | [] => false
  | RoundFetchObservation _ _ :: _ => true
  | RoundRetireObservation _ _ _ :: rest => collecting_observes_fetch rest
  end.

Definition collecting_timing_label (miss : bool) (events : list machine_round_observation) :=
  if miss then LocalCacheMiss else
  if collecting_observes_fetch events then LocalCacheHit else LocalNoAccess.

Definition collecting_prepared_label prepared :=
  collecting_timing_label (collecting_prepared_miss prepared)
    (collecting_prepared_events prepared).

Definition machine_local_prepared_label prepared :=
  collecting_timing_label
    (match machine_round_prepared_request prepared with Some _ => true | None => false end)
    (machine_round_prepared_events prepared).

Lemma collecting_observes_fetch_contains abstract concrete :
  Forall2 collecting_event_gamma abstract concrete ->
  collecting_observes_fetch abstract = collecting_observes_fetch concrete.
Proof.
  intro H. induction H; [reflexivity|]. inversion H; subst; simpl; auto.
Qed.

Theorem collecting_prepared_label_contains abstract concrete :
  collecting_prepared_gamma abstract concrete ->
  collecting_prepared_label abstract = machine_local_prepared_label concrete.
Proof.
  intros [_ [Hmiss Hevents]].
  unfold collecting_prepared_label, machine_local_prepared_label,
    collecting_timing_label.
  rewrite Hmiss, (collecting_observes_fetch_contains Hevents). reflexivity.
Qed.

Record collecting_timed_output := CollectingTimedOutput {
  collecting_timed_after : collecting_timed_state;
  collecting_timed_output_label : local_round_label;
  collecting_timed_output_events : list machine_round_observation
}.

Definition collecting_time_prepared delay clock prepared :=
  CollectingTimedOutput
    (collecting_prepared_after prepared,
     local_round_advance delay clock (collecting_prepared_label prepared))
    (collecting_prepared_label prepared) (collecting_prepared_events prepared).

Definition collecting_timed_prepare model delay (before : collecting_timed_state) :=
  match collecting_prepare_valid model (fst before) with
  | RoundCoreUnknown reason => RoundCoreUnknown reason
  | RoundCoreSuccess outputs =>
      RoundCoreSuccess (map (collecting_time_prepared delay (snd before)) outputs)
  end.

(* The environment supplies an actual bounded completion, as required by the
   independent local_pending_service contract.  Structural preparation does
   not consult this clock; the inherited LR clock is irrelevant to this new
   local-memory profile. *)
Inductive machine_local_timed_step model delay :
    machine_local_timed_state -> local_round_label -> machine_local_timed_state -> Prop :=
| MachineLocalTimedStep core clock prepared afterClock :
    machine_round_prepare_valid model core = RoundCoreSuccess prepared ->
    local_round_step delay clock (machine_local_prepared_label prepared) afterClock ->
    machine_local_timed_step model delay (core, clock)
      (machine_local_prepared_label prepared)
      (machine_round_prepared_after prepared, afterClock).

Theorem machine_local_pending_completion model delay core clock prepared
    (pending : nat -> Q -> Prop) (departure : nat -> Q -> Q -> Prop) :
  local_pending_service pending departure delay ->
  machine_round_prepare_valid model core = RoundCoreSuccess prepared ->
  (machine_local_prepared_label prepared = LocalCacheMiss ->
    pending (round_core_next_request core) clock) ->
  exists afterClock,
    machine_local_timed_step model delay (core, clock)
      (machine_local_prepared_label prepared)
      (machine_round_prepared_after prepared, afterClock).
Proof.
  intros Hservice Hprepare Hpending.
  destruct (machine_local_prepared_label prepared) eqn:Hlabel.
  - exists (clock + 1).
    rewrite <- Hlabel. constructor; [exact Hprepare|]. rewrite Hlabel. constructor.
  - exists (clock + 1).
    rewrite <- Hlabel. constructor; [exact Hprepare|]. rewrite Hlabel. constructor.
  - destruct (local_pending_service_completed_round
      (round_core_next_request core) clock Hservice (Hpending eq_refl))
      as [finish [Hdeparture Hround]].
    exists (Qmax (clock + 1) finish).
    rewrite <- Hlabel. constructor; [exact Hprepare|]. rewrite Hlabel. exact Hround.
Qed.

Theorem collecting_time_prepared_contains delay upperClock concreteClock
    abstract concrete afterClock :
  collecting_prepared_gamma abstract concrete -> concreteClock <= upperClock ->
  local_round_step delay concreteClock (machine_local_prepared_label concrete) afterClock ->
  collecting_timed_gamma
    (collecting_timed_after (collecting_time_prepared delay upperClock abstract))
    (machine_round_prepared_after concrete, afterClock).
Proof.
  intros Hprepared Hclock Hstep.
  pose proof (collecting_prepared_label_contains Hprepared) as Hlabel.
  destruct Hprepared as [Hcore _]. split; simpl; [exact Hcore|].
  rewrite Hlabel. eapply local_round_clock_contains; eauto.
Qed.

Theorem collecting_timed_prepare_contains model delay abstract concrete outputs label after :
  collecting_timed_gamma abstract concrete ->
  collecting_timed_prepare model delay abstract = RoundCoreSuccess outputs ->
  machine_local_timed_step model delay concrete label after ->
  exists output, In output outputs /\
    collecting_timed_output_label output = label /\
    collecting_timed_gamma (collecting_timed_after output) after.
Proof.
  intros [Hcore Hclock] Houtputs Hstep.
  inversion Hstep as [core clock prepared afterClock Hprepare Htime]; subst.
  cbn in Hcore, Hclock. unfold collecting_timed_prepare in Houtputs.
  destruct (collecting_prepare_valid model (fst abstract)) as [preparedOutputs|reason]
    eqn:Habstract; [|discriminate].
  inversion Houtputs; subst outputs.
  destruct (collecting_prepare_valid_contains model (fst abstract) core preparedOutputs
    prepared Hcore Habstract Hprepare)
    as [preparedOutput [Hin Hgamma]].
  exists (collecting_time_prepared delay (snd abstract) preparedOutput).
  split; [apply in_map; exact Hin|]. split.
  - simpl. apply collecting_prepared_label_contains. exact Hgamma.
  - eapply collecting_time_prepared_contains; eauto.
Qed.

Theorem machine_local_timed_step_charge model delay before label after :
  machine_local_timed_step model delay before label after ->
  snd after - snd before <= local_round_charge delay label.
Proof. intro Hstep. inversion Hstep; subst; simpl. eapply local_round_charge_sound; eauto. Qed.

Theorem machine_local_timed_step_progress model delay before label after :
  machine_local_timed_step model delay before label after -> snd before + 1 <= snd after.
Proof. intro Hstep. inversion Hstep; subst; simpl. eapply local_round_clock_progress; eauto. Qed.

Inductive machine_local_timed_trace model delay :
    machine_local_timed_state -> list local_round_label -> machine_local_timed_state -> Prop :=
| machine_local_timed_trace_nil state : machine_local_timed_trace model delay state [] state
| machine_local_timed_trace_cons before label middle labels after :
    machine_local_timed_step model delay before label middle ->
    machine_local_timed_trace model delay middle labels after ->
    machine_local_timed_trace model delay before (label :: labels) after.

Theorem machine_local_timed_trace_clock model delay before labels after :
  machine_local_timed_trace model delay before labels after ->
  local_round_trace delay (snd before) labels (snd after).
Proof.
  intro Htrace. induction Htrace; [constructor|].
  eapply local_round_trace_cons; [|exact IHHtrace].
  inversion H; subst; assumption.
Qed.

Theorem machine_local_timed_trace_charge model delay before labels after :
  machine_local_timed_trace model delay before labels after ->
  snd after - snd before <= local_round_charge_sum delay labels.
Proof.
  intro Htrace. apply local_round_charge_telescoping.
  eapply machine_local_timed_trace_clock; eauto.
Qed.

Theorem machine_local_timed_trace_bound model delay before labels after bound :
  machine_local_timed_trace model delay before labels after ->
  local_round_charge_sum delay labels <= bound -> snd after - snd before <= bound.
Proof.
  intros Htrace Hbound. pose proof (machine_local_timed_trace_charge Htrace). lra.
Qed.

Lemma collecting_timed_output_charge model delay before outputs output :
  collecting_timed_prepare model delay before = RoundCoreSuccess outputs ->
  In output outputs ->
  snd (collecting_timed_after output) - snd before ==
    local_round_charge delay (collecting_timed_output_label output).
Proof.
  unfold collecting_timed_prepare.
  destruct (collecting_prepare_valid model (fst before)) as [prepared|reason];
    [|discriminate].
  intros Hprepare Hin. inversion Hprepare; subst outputs.
  apply in_map_iff in Hin as [chosen [<- Hin]]. simpl.
  unfold local_round_advance. ring.
Qed.

Inductive collecting_timed_trace model delay :
    collecting_timed_state -> list local_round_label -> collecting_timed_state -> Prop :=
| collecting_timed_trace_nil state : collecting_timed_trace model delay state [] state
| collecting_timed_trace_cons before outputs output labels after :
    collecting_timed_prepare model delay before = RoundCoreSuccess outputs ->
    In output outputs ->
    collecting_timed_trace model delay (collecting_timed_after output) labels after ->
    collecting_timed_trace model delay before (collecting_timed_output_label output :: labels) after.

Theorem collecting_timed_trace_exact_charge model delay before labels after :
  collecting_timed_trace model delay before labels after ->
  snd after - snd before == local_round_charge_sum delay labels.
Proof.
  intro Htrace. induction Htrace; simpl; [ring|].
  pose proof (@collecting_timed_output_charge model delay before outputs output H H0). lra.
Qed.

Print Assumptions collecting_timed_prepare_contains.
Print Assumptions machine_local_pending_completion.
Print Assumptions machine_local_timed_trace_bound.
Print Assumptions collecting_timed_trace_exact_charge.
