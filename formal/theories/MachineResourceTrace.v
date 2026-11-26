(* SPDX-License-Identifier: BSD-3-Clause
   Proof-side resource observation. No LR service/finish bound is a constructor
   premise. The original preparation and its after-state are authoritative.
   The LR block here is a derived history accumulator, not a resource guarantee. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import MachineRoundCore CollectingTimedRound LocalRoundTiming
 LRPendingEvents LRSemantics LRIndexedPendingStep MachineServiceEvents
 MachineLRCoherent MachineLRCoherentObserved.
Import ListNotations.
Local Open Scope Q_scope.

Definition machine_resource_round rho (departure:nat->Q->Prop) service prepared middle :=
 match machine_service_request (lr_service_clock service) prepared with
 | None => middle = {|lr_service_clock:=lr_service_clock service+1;
                      lr_service_block:=lr_service_block service|}
 | Some request => exists finish, departure (lr_pending_id request) finish /\
     middle=indexed_request_after rho service (lr_pending_size request) finish
 end.

Lemma machine_resource_round_matches rho departure service prepared middle :
 machine_resource_round rho departure service prepared middle ->
 machine_departure_matches rho departure service prepared middle.
Proof.
 unfold machine_resource_round,machine_departure_matches.
 destruct (machine_service_request _ _); auto.
Qed.

Lemma machine_service_matches_resource theta rho departure service prepared middle :
 lr_service_step theta rho (machine_service_event prepared) service middle ->
 machine_departure_matches rho departure service prepared middle ->
 machine_resource_round rho departure service prepared middle.
Proof.
 intros Hservice Hmatch.
 unfold machine_resource_round,machine_departure_matches in *.
 destruct (machine_service_request (lr_service_clock service) prepared) eqn:Hr; [exact Hmatch|].
 assert (He:machine_service_event prepared=LRServiceIdle).
 { unfold machine_service_request in Hr; unfold machine_service_event.
   destruct (machine_round_prepared_request prepared); [discriminate|reflexivity]. }
 rewrite He in Hservice; inversion Hservice; reflexivity.
Qed.

(* Request identity, owner and size come from the emitted record. Only arrival
   is rebased to the actual external clock; the inert legacy clock is not used. *)
Theorem machine_resource_request_origin clock prepared request :
 machine_service_request clock prepared=Some request ->
 exists emitted,
 machine_round_prepared_request prepared=Some emitted /\
 lr_pending_id request=lr_pending_id emitted /\
 lr_pending_owner request=lr_pending_owner emitted /\
 lr_pending_arrival request=clock /\
 lr_pending_size request=lr_pending_size emitted /\
 machine_service_event prepared=LRServiceRequest (lr_pending_size request) /\
 machine_local_prepared_label prepared=LocalCacheMiss.
Proof.
 unfold machine_service_request.
 destruct (machine_round_prepared_request prepared) as [emitted|] eqn:He; [|discriminate].
 intro H; inversion H; subst request.
 exists emitted; split; [reflexivity|]. simpl.
 repeat split; try reflexivity.
 - unfold machine_service_event; rewrite He; reflexivity.
 - unfold machine_local_prepared_label,collecting_timing_label; rewrite He; reflexivity.
Qed.

Section Trace.
Context {Architecture:Type}.
Variable prepare:Architecture -> machine_round_core ->
 machine_round_result (Architecture*machine_round_prepared).
Variable present:Architecture -> Prop.
Variable rho:Q.
Variable departure:nat->Q->Prop.
Inductive machine_resource_trace :
 (Architecture*machine_round_core) -> lr_service_state ->
 list local_round_label -> list machine_round_observation ->
 (Architecture*machine_round_core) -> lr_service_state -> Prop :=
| MachineResourceNil state service :
 machine_resource_trace state service [] [] state service
| MachineResourceSnoc beginning initial labels events state core service next prepared middle :
 machine_resource_trace beginning initial labels events (state,core) service ->
 present state ->
 prepare state core=RoundCoreSuccess(next,prepared) ->
 machine_resource_round rho departure service prepared middle ->
 machine_resource_trace beginning initial
 (labels++[machine_local_prepared_label prepared])
 (events++machine_round_prepared_events prepared)
 (next,machine_round_prepared_after prepared) middle.
End Trace.

Theorem machine_coherent_trace_erases {Architecture:Type} prepare present theta rho departure
 (before:Architecture*machine_round_core) service labels events after finish :
 machine_lr_coherent_observed prepare present theta rho departure before service labels events after finish ->
 machine_resource_trace prepare present rho departure before service labels events after finish.
Proof.
 intro H; induction H; [constructor|].
 econstructor; eauto using machine_service_matches_resource.
Qed.
Print Assumptions machine_resource_request_origin.
Print Assumptions machine_resource_round_matches.
Print Assumptions machine_coherent_trace_erases.
