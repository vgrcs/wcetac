(* SPDX-License-Identifier: BSD-3-Clause
   Observations and resource history follow the same executable rounds. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import MachineRoundCore CollectingTimedRound LocalRoundTiming
 LRSemantics MachineServiceEvents MachineLRExecution MachineLRObserved MachineLRCoherent MachineLRInfinite.
Import ListNotations.
Local Open Scope Q_scope.
Section Observed.
Context {Architecture:Type}.
Variable prepare:Architecture -> machine_round_core ->
 machine_round_result (Architecture*machine_round_prepared).
Variable present:Architecture -> Prop.
Variables theta rho:Q.
Variable departure:nat -> Q -> Prop.
Inductive machine_lr_coherent_observed :
 (Architecture*machine_round_core) -> lr_service_state ->
 list local_round_label -> list machine_round_observation ->
 (Architecture*machine_round_core) -> lr_service_state -> Prop :=
| MachineLRCoherentObservedNil state service :
 machine_lr_coherent_observed state service [] [] state service
| MachineLRCoherentObservedSnoc beginning initial labels events state core service next prepared middle :
 machine_lr_coherent_observed beginning initial labels events (state,core) service ->
 present state ->
 prepare state core=RoundCoreSuccess(next,prepared) ->
 lr_service_step theta rho (machine_service_event prepared) service middle ->
 machine_departure_matches rho departure service prepared middle ->
 machine_lr_coherent_observed beginning initial
 (labels++[machine_local_prepared_label prepared])
 (events++machine_round_prepared_events prepared)
 (next,machine_round_prepared_after prepared) middle.

Theorem machine_coherent_observed_projects before service labels events after finish :
 machine_lr_coherent_observed before service labels events after finish ->
 machine_lr_observed_trace prepare present theta rho before service labels events after finish.
Proof.
 intro H; induction H; [constructor|].
 eapply machine_lr_observed_append; [exact IHmachine_lr_coherent_observed|].
 rewrite <-(app_nil_r (machine_round_prepared_events prepared)).
 econstructor; eauto; constructor.
Qed.

Theorem machine_coherent_observed_resource before service labels events after finish :
 machine_lr_coherent_observed before service labels events after finish ->
 exists requests serviceEvents,
 machine_lr_coherent_trace prepare theta rho departure (fst before) (snd before) service
 requests serviceEvents (fst after) (snd after) finish.
Proof.
 intro H; induction H.
 - exists [],[]; constructor.
 - destruct IHmachine_lr_coherent_observed as [requests [serviceEvents Hp]].
   exists (requests++emitted_requests (lr_service_clock service) prepared),
   (serviceEvents++[machine_service_event prepared]).
   econstructor; eauto.
   replace (emitted_requests (lr_service_clock service) prepared) with
   (emitted_requests (lr_service_clock service) prepared++[]) by apply app_nil_r.
   econstructor; eauto; constructor.
Qed.
Definition machine_lr_coherent_infinite
 (states:nat->Architecture*machine_round_core) (services:nat->lr_service_state) :=
 forall n,present (fst(states n)) /\ exists prepared,
 prepare (fst(states n)) (snd(states n))=RoundCoreSuccess(fst(states(S n)),prepared) /\
 snd(states(S n))=machine_round_prepared_after prepared /\
 lr_service_step theta rho (machine_service_event prepared) (services n) (services(S n)) /\
 machine_departure_matches rho departure (services n) prepared (services(S n)).

Theorem machine_coherent_infinite_projects states services :
 machine_lr_coherent_infinite states services ->
 machine_lr_infinite_execution prepare present theta rho states services.
Proof.
 intros H n; destruct (H n) as [Hp [prepared [Hprepare [Hafter [Hservice Hmatch]]]]].
 split; [exact Hp|]; exists prepared; auto.
Qed.
End Observed.
Print Assumptions machine_coherent_observed_projects.
Print Assumptions machine_coherent_observed_resource.
Print Assumptions machine_coherent_infinite_projects.
