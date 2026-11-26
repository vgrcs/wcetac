(* SPDX-License-Identifier: BSD-3-Clause
   A resource's obligations are scoped to prefixes consistent with its own
   departures. This refines, rather than changes, the existing LR semantics.
   It does not assert that RR supplies rational-time pending service. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import MachineRoundCore LRPendingEvents LRSemantics
 MachineServiceEvents MachineLRExecution MachineLRRealization MachineLRPaths
 LRArithmetic LRGlobalAccounting LRIndexedPendingStep.
Import ListNotations.
Local Open Scope Q_scope.
Section Coherent.
Context {Architecture:Type}.
Variable prepare:Architecture -> machine_round_core ->
 machine_round_result (Architecture*machine_round_prepared).
Variables theta rho:Q.
Variable departure:nat -> Q -> Prop.

Definition machine_departure_matches service prepared middle : Prop :=
 match machine_service_request (lr_service_clock service) prepared with
 | None => True
 | Some request => exists finish, departure (lr_pending_id request) finish /\
     middle=indexed_request_after rho service (lr_pending_size request) finish
 end.

Inductive machine_lr_coherent_trace :
 Architecture -> machine_round_core -> lr_service_state ->
 list lr_pending_request -> list lr_service_event ->
 Architecture -> machine_round_core -> lr_service_state -> Prop :=
| MachineLRCoherentNil state core service :
 machine_lr_coherent_trace state core service [] [] state core service
| MachineLRCoherentSnoc initial initialcore initialservice requests events state core service
 next prepared middle :
 machine_lr_coherent_trace initial initialcore initialservice requests events state core service ->
 prepare state core=RoundCoreSuccess(next,prepared) ->
 machine_lr_trace prepare theta rho state core service
 (emitted_requests (lr_service_clock service) prepared) [machine_service_event prepared]
 next (machine_round_prepared_after prepared) middle ->
 machine_departure_matches service prepared middle ->
 machine_lr_coherent_trace initial initialcore initialservice
 (requests++emitted_requests (lr_service_clock service) prepared)
 (events++[machine_service_event prepared]) next (machine_round_prepared_after prepared) middle.

Theorem machine_lr_coherent_projects initial initialcore initialservice requests events state core service :
 machine_lr_coherent_trace initial initialcore initialservice requests events state core service ->
 machine_lr_trace prepare theta rho initial initialcore initialservice requests events state core service.
Proof.
 intro H; induction H; [constructor|].
 eapply machine_lr_trace_append; eauto.
Qed.

Variable initial:Architecture.
Variable initialcore:machine_round_core.
Variable amount:Q.
Variable delivered:nat -> Q -> Q.
Record machine_coherent_resource : Prop := {
 coherent_resource_accounting : indexed_global_accounting (fun _=>amount) delivered;
 coherent_resource_fifo : indexed_global_fifo (fun _=>amount) delivered;
 coherent_resource_pending :
 forall requests events state core service next prepared request,
 machine_lr_coherent_trace initial initialcore (lr_service_initial theta)
 requests events state core service ->
 prepare state core=RoundCoreSuccess(next,prepared) ->
 machine_service_request (lr_service_clock service) prepared=Some request ->
 machine_owner_pending_service theta rho requests service request delivered /\
 (forall time, delivered (lr_pending_id request) time == amount ->
 exists finish, departure (lr_pending_id request) finish /\ finish<=time) /\
 (forall first second, departure (lr_pending_id request) first ->
 departure (lr_pending_id request) second -> first==second) /\
 (forall finish, departure (lr_pending_id request) finish -> lr_service_clock service<=finish)
}.

(* Compatibility is one-way: the historical all-prefix premise implies this
   restricted premise, not conversely. Existing results remain valid. *)
Theorem machine_path_resource_implies_coherent :
 machine_path_resource prepare theta rho initial initialcore amount delivered departure ->
 machine_coherent_resource.
Proof.
 intros [Ha Hf Hp]; constructor; try assumption.
 intros; eapply Hp; eauto using machine_lr_coherent_projects.
Qed.
End Coherent.

From WcetProof Require Import CfgRound MemoryPipelineRound.

Theorem cfg_coherent_fetch_extends program parameters theta rho initial initialcore
 delivered departure requests events state core service next prepared request :
 0<=theta -> 0<rho ->
 machine_coherent_resource (cfg_prepare program parameters) theta rho departure initial initialcore
 (round_core_model_request_size parameters) delivered ->
 machine_lr_coherent_trace (cfg_prepare program parameters) theta rho departure
 initial initialcore (lr_service_initial theta) requests events state core service ->
 cfg_prepare program parameters state core=RoundCoreSuccess(next,prepared) ->
 machine_service_request (lr_service_clock service) prepared=Some request ->
 exists finish, departure (lr_pending_id request) finish /\
 finish<=lr_finish theta rho (lr_service_clock service) (lr_service_envelope theta rho service) (lr_pending_size request) /\
 machine_lr_coherent_trace (cfg_prepare program parameters) theta rho departure
 initial initialcore (lr_service_initial theta) (requests++[request])
 (events++[machine_service_event prepared]) next (machine_round_prepared_after prepared)
 (indexed_request_after rho service (lr_pending_size request) finish).
Proof.
 intros Ht Hr [Ha Hf Hp] Hprefix Hprepare Hrequest.
 destruct (Hp _ _ _ _ _ _ _ _ Hprefix Hprepare Hrequest) as [Hs [Hd [Hu Hc]]].
 pose proof (machine_lr_coherent_projects _ _ _ _ _ _ _ _ _ _ _ _ Hprefix) as Hlocal.
 destruct (cfg_lr_next_fetch_realized _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
 Ht Hr Hlocal Hprepare Hrequest Ha Hf Hs Hd Hu Hc) as [finish [Hdep [Hb Hstep]]].
 exists finish; split; [exact Hdep|]; split; [exact Hb|].
 assert (He:emitted_requests (lr_service_clock service) prepared=[request]).
 { unfold emitted_requests; rewrite Hrequest; reflexivity. }
 rewrite <-He. econstructor; eauto.
 - rewrite He; exact Hstep.
 - unfold machine_departure_matches; rewrite Hrequest. exists finish; auto.
Qed.
Print Assumptions cfg_coherent_fetch_extends.

Theorem memory_coherent_fetch_extends program parameters theta rho initial initialcore
 delivered departure requests events state core service next prepared request :
 0<=theta -> 0<rho ->
 machine_coherent_resource (memory_pipeline_prepare program parameters) theta rho departure initial initialcore
 (round_core_model_request_size parameters) delivered ->
 machine_lr_coherent_trace (memory_pipeline_prepare program parameters) theta rho departure
 initial initialcore (lr_service_initial theta) requests events state core service ->
 memory_pipeline_prepare program parameters state core=RoundCoreSuccess(next,prepared) ->
 machine_service_request (lr_service_clock service) prepared=Some request ->
 exists finish, departure (lr_pending_id request) finish /\
 finish<=lr_finish theta rho (lr_service_clock service) (lr_service_envelope theta rho service) (lr_pending_size request) /\
 machine_lr_coherent_trace (memory_pipeline_prepare program parameters) theta rho departure
 initial initialcore (lr_service_initial theta) (requests++[request])
 (events++[machine_service_event prepared]) next (machine_round_prepared_after prepared)
 (indexed_request_after rho service (lr_pending_size request) finish).
Proof.
 intros Ht Hr [Ha Hf Hp] Hprefix Hprepare Hrequest.
 destruct (Hp _ _ _ _ _ _ _ _ Hprefix Hprepare Hrequest) as [Hs [Hd [Hu Hc]]].
 pose proof (machine_lr_coherent_projects _ _ _ _ _ _ _ _ _ _ _ _ Hprefix) as Hlocal.
 destruct (memory_lr_next_fetch_realized _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
 Ht Hr Hlocal Hprepare Hrequest Ha Hf Hs Hd Hu Hc) as [finish [Hdep [Hb Hstep]]].
 exists finish; split; [exact Hdep|]; split; [exact Hb|].
 assert (He:emitted_requests (lr_service_clock service) prepared=[request]).
 { unfold emitted_requests; rewrite Hrequest; reflexivity. }
 rewrite <-He. econstructor; eauto.
 - rewrite He; exact Hstep.
 - unfold machine_departure_matches; rewrite Hrequest. exists finish; auto.
Qed.
Print Assumptions memory_coherent_fetch_extends.

Section Idle.
Context {Architecture:Type}.
Variable prepare:Architecture -> machine_round_core ->
 machine_round_result (Architecture*machine_round_prepared).
Variables theta rho:Q.
Variable departure:nat -> Q -> Prop.
Theorem machine_coherent_idle_extends initial initialcore initialservice
 requests events state core service next prepared :
 machine_lr_coherent_trace prepare theta rho departure initial initialcore initialservice
 requests events state core service ->
 prepare state core=RoundCoreSuccess(next,prepared) ->
 machine_service_request (lr_service_clock service) prepared=None ->
 machine_lr_coherent_trace prepare theta rho departure initial initialcore initialservice
 requests (events++[machine_service_event prepared]) next (machine_round_prepared_after prepared)
 {|lr_service_clock:=lr_service_clock service+1;lr_service_block:=lr_service_block service|}.
Proof.
 intros Hprefix Hp Hr.
 assert (He:emitted_requests (lr_service_clock service) prepared=[]).
 { unfold emitted_requests; rewrite Hr; reflexivity. }
 rewrite <- (app_nil_r requests), <- He.
 econstructor; eauto.
 - rewrite He; eapply machine_lr_idle_realized; eauto.
 - unfold machine_departure_matches; rewrite Hr; exact I.
Qed.
End Idle.
Print Assumptions machine_lr_coherent_projects.
Print Assumptions machine_path_resource_implies_coherent.
Print Assumptions machine_coherent_idle_extends.
