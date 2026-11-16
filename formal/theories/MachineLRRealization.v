(* SPDX-License-Identifier: BSD-3-Clause
   Complete the next emitted request using derived owner accounting.
   The resource guarantee is on the computed owner prefix while pending;
   it is not a supplied endpoint or a promise that the request has completed. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import LRArithmetic LRService LRCompletion LRPendingEvents
 LRPendingOwnership LRPendingStreams LRStreamRecurrence LRRoundHistory LRSemantics
 LRUnitService LRGlobalAccounting LRIndexedPendingStep MachineLROwnerAccounting
 MachineLRPending MachineLRExecution MachineServiceEvents MachineRoundCore.
Import ListNotations.
Local Open Scope Q_scope.

Definition machine_owner_pending_service theta rho history service request delivered :=
 forall earlier,
 In (earlier++[request])
 (map lr_pending_period_requests (lr_pending_partition rho (history++[request]))) ->
 lr_pending_service theta rho
 (lr_busy_extend rho (lr_service_block service) (lr_service_clock service) (lr_pending_size request))
 (unit_service delivered (map lr_pending_id earlier++[lr_pending_id request])).

Theorem machine_derived_pending_contract theta rho history service request start size delivered departure :
 0 <= theta -> 0 < rho -> lr_service_work_nonnegative service ->
 lr_round_history_matches theta rho history service ->
 lr_pending_arrival request=lr_service_clock service ->
 map lr_pending_id (history++[request])=seq start (length(history++[request])) ->
 (forall r,In r (history++[request]) -> size(lr_pending_id r)=lr_pending_size r) ->
 indexed_global_accounting size delivered -> indexed_global_fifo size delivered ->
 machine_owner_pending_service theta rho history service request delivered ->
 (forall time,delivered (lr_pending_id request) time == size(lr_pending_id request) ->
 exists finish,departure (lr_pending_id request) finish /\ finish<=time) ->
 (forall first second,departure (lr_pending_id request) first ->
 departure (lr_pending_id request) second -> first==second) ->
 (forall finish,departure (lr_pending_id request) finish -> lr_service_clock service<=finish) ->
 exists earlier,indexed_pending_contract theta rho service earlier (lr_pending_id request) []
 size delivered departure.
Proof.
 intros Ht Hr Hw Hhistory Harrival Hids Hsizes Ha Hfifo Hservice Hd Hu Hc.
 destruct (machine_selected_owner_prefix_accounting _ _ _ _ _ _ _ _
 Ht Hhistory Harrival Hids Hsizes Ha Hfifo) as [earlier [Hin [Hwork [Haccount Horder]]]].
 assert (Hs:size(lr_pending_id request)=lr_pending_size request).
 { apply Hsizes; apply in_or_app; right; simpl; auto. }
 exists (map lr_pending_id earlier).
 constructor; try assumption.
 - destruct (Ha (lr_pending_id request) 0) as [Hnonneg Hupper].
   eapply Qle_trans; eauto.
 - rewrite Hs; exact Hwork.
 - rewrite Hs. apply Hservice; exact Hin.
Qed.

Section Execution.
Context {Architecture:Type}.
Variable prepare : Architecture -> machine_round_core ->
 machine_round_result (Architecture * machine_round_prepared).
Theorem machine_derived_preparation_realized theta rho history service state core next prepared request start size delivered departure :
 prepare state core=RoundCoreSuccess(next,prepared) ->
 machine_service_request (lr_service_clock service) prepared=Some request ->
 0 <= theta -> 0 < rho -> lr_service_work_nonnegative service ->
 lr_round_history_matches theta rho history service ->
 lr_pending_arrival request=lr_service_clock service ->
 map lr_pending_id (history++[request])=seq start (length(history++[request])) ->
 (forall r,In r (history++[request]) -> size(lr_pending_id r)=lr_pending_size r) ->
 indexed_global_accounting size delivered -> indexed_global_fifo size delivered ->
 machine_owner_pending_service theta rho history service request delivered ->
 (forall time,delivered (lr_pending_id request) time == size(lr_pending_id request) ->
 exists finish,departure (lr_pending_id request) finish /\ finish<=time) ->
 (forall first second,departure (lr_pending_id request) first ->
 departure (lr_pending_id request) second -> first==second) ->
 (forall finish,departure (lr_pending_id request) finish -> lr_service_clock service<=finish) ->
 exists finish,departure (lr_pending_id request) finish /\
 finish<=lr_finish theta rho (lr_service_clock service) (lr_service_envelope theta rho service) (lr_pending_size request) /\
 machine_lr_trace prepare theta rho state core service [request] [machine_service_event prepared]
 next (machine_round_prepared_after prepared) (indexed_request_after rho service (lr_pending_size request) finish).
Proof.
 intros Hp Hrequest Ht Hr Hw Hhistory Harrival Hids Hsizes Ha Hfifo Hservice Hd Hu Hc.
 destruct (machine_derived_pending_contract _ _ _ _ _ _ _ _ _
 Ht Hr Hw Hhistory Harrival Hids Hsizes Ha Hfifo Hservice Hd Hu Hc) as [earlier Hcontract].
 eapply machine_pending_preparation_realized; [exact Hp|exact Hrequest| |exact Hcontract].
 apply Hsizes; apply in_or_app; right; simpl; auto.
Qed.
End Execution.

From WcetProof Require Import CfgRound MemoryPipelineRound MachineLRHistory MachineLRRequestSizes.

Theorem cfg_lr_next_fetch_realized program parameters theta rho state core requests events final last service
 next prepared request delivered departure :
 0 <= theta -> 0 < rho ->
 cfg_lr_trace program parameters theta rho state core (lr_service_initial theta)
 requests events final last service ->
 cfg_prepare program parameters final last=RoundCoreSuccess(next,prepared) ->
 machine_service_request (lr_service_clock service) prepared=Some request ->
 indexed_global_accounting (fun _ => round_core_model_request_size parameters) delivered ->
 indexed_global_fifo (fun _ => round_core_model_request_size parameters) delivered ->
 machine_owner_pending_service theta rho requests service request delivered ->
 (forall time,delivered (lr_pending_id request) time == round_core_model_request_size parameters ->
 exists finish,departure (lr_pending_id request) finish /\ finish<=time) ->
 (forall first second,departure (lr_pending_id request) first ->
 departure (lr_pending_id request) second -> first==second) ->
 (forall finish,departure (lr_pending_id request) finish -> lr_service_clock service<=finish) ->
 exists finish,departure (lr_pending_id request) finish /\
 finish<=lr_finish theta rho (lr_service_clock service) (lr_service_envelope theta rho service) (lr_pending_size request) /\
 cfg_lr_trace program parameters theta rho final last service [request] [machine_service_event prepared]
 next (machine_round_prepared_after prepared) (indexed_request_after rho service (lr_pending_size request) finish).
Proof.
 intros Ht Hr Htrace Hp Hrequest Ha Hfifo Hservice Hd Hu Hc.
 eapply machine_derived_preparation_realized with
 (history:=requests) (start:=round_core_next_request core)
 (size:=fun _ => round_core_model_request_size parameters) (delivered:=delivered);
 try eassumption.
 - eapply lr_service_run_preserves_work.
   + eapply machine_lr_service_projection; exact Htrace.
   + apply lr_service_initial_work_nonnegative.
 - eapply machine_lr_initial_history; eauto.
 - exact (proj2 (cfg_service_request_identity _ _ _ _ _ _ _ _ Hp Hrequest)).
 - eapply cfg_lr_emission_extends_indices; eauto.
 - eapply cfg_lr_extended_sizes; eauto.
Qed.

Theorem memory_lr_next_fetch_realized program parameters theta rho state core requests events final last service
 next prepared request delivered departure :
 0 <= theta -> 0 < rho ->
 memory_lr_trace program parameters theta rho state core (lr_service_initial theta)
 requests events final last service ->
 memory_pipeline_prepare program parameters final last=RoundCoreSuccess(next,prepared) ->
 machine_service_request (lr_service_clock service) prepared=Some request ->
 indexed_global_accounting (fun _ => round_core_model_request_size parameters) delivered ->
 indexed_global_fifo (fun _ => round_core_model_request_size parameters) delivered ->
 machine_owner_pending_service theta rho requests service request delivered ->
 (forall time,delivered (lr_pending_id request) time == round_core_model_request_size parameters ->
 exists finish,departure (lr_pending_id request) finish /\ finish<=time) ->
 (forall first second,departure (lr_pending_id request) first ->
 departure (lr_pending_id request) second -> first==second) ->
 (forall finish,departure (lr_pending_id request) finish -> lr_service_clock service<=finish) ->
 exists finish,departure (lr_pending_id request) finish /\
 finish<=lr_finish theta rho (lr_service_clock service) (lr_service_envelope theta rho service) (lr_pending_size request) /\
 memory_lr_trace program parameters theta rho final last service [request] [machine_service_event prepared]
 next (machine_round_prepared_after prepared) (indexed_request_after rho service (lr_pending_size request) finish).
Proof.
 intros Ht Hr Htrace Hp Hrequest Ha Hfifo Hservice Hd Hu Hc.
 eapply machine_derived_preparation_realized with
 (history:=requests) (start:=round_core_next_request core)
 (size:=fun _ => round_core_model_request_size parameters) (delivered:=delivered);
 try eassumption.
 - eapply lr_service_run_preserves_work.
   + eapply machine_lr_service_projection; exact Htrace.
   + apply lr_service_initial_work_nonnegative.
 - eapply machine_lr_initial_history; eauto.
 - exact (proj2 (memory_service_request_identity _ _ _ _ _ _ _ _ Hp Hrequest)).
 - eapply memory_lr_emission_extends_indices; eauto.
 - eapply memory_lr_extended_sizes; eauto.
Qed.
