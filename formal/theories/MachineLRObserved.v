(* SPDX-License-Identifier: BSD-3-Clause
   Observations of executable LR rounds for graph/count composition.
   No new scheduling rule: every step uses the existing preparation function
   and LR service step. The source-running predicate matches the local profile. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import MachineRoundCore CollectingTimedRound LocalRoundTiming
 LRSemantics MachineServiceEvents MachineLRExecution.
Import ListNotations.
Local Open Scope Q_scope.
Section Observed.
Context {Architecture:Type}.
Variable prepare:Architecture -> machine_round_core ->
 machine_round_result (Architecture*machine_round_prepared).
Variable present:Architecture -> Prop.
Variables theta rho:Q.
Inductive machine_lr_observed_trace :
 (Architecture*machine_round_core) -> lr_service_state ->
 list local_round_label -> list machine_round_observation ->
 (Architecture*machine_round_core) -> lr_service_state -> Prop :=
| MachineLRObservedNil state service :
 machine_lr_observed_trace state service [] [] state service
| MachineLRObservedCons state core service next prepared middle labels events final finish :
 present state ->
 prepare state core=RoundCoreSuccess(next,prepared) ->
 lr_service_step theta rho (machine_service_event prepared) service middle ->
 machine_lr_observed_trace (next,machine_round_prepared_after prepared) middle labels events final finish ->
 machine_lr_observed_trace (state,core) service
 (machine_local_prepared_label prepared::labels)
 (machine_round_prepared_events prepared++events) final finish.

Theorem machine_lr_observed_projects before service labels observations after finish :
 machine_lr_observed_trace before service labels observations after finish ->
 exists requests events,
 machine_lr_trace prepare theta rho (fst before) (snd before) service
 requests events (fst after) (snd after) finish.
Proof.
 intro H; induction H.
 - exists [],[]; destruct state; constructor.
 - destruct IHmachine_lr_observed_trace as [requests [events0 Htrace]].
   exists (emitted_requests (lr_service_clock service) prepared++requests),
   (machine_service_event prepared::events0).
   econstructor; eauto.
Qed.
End Observed.
