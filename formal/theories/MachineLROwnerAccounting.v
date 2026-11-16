(* SPDX-License-Identifier: BSD-3-Clause
   Derive the selected owner's prefix accounting from executable-history
   correspondence and the resource's global indexed accounting laws. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import LRService LRPendingEvents LRPendingOwnership LRPendingStreams
 LRStreamRecurrence LRRoundHistory LRSemantics LRUnitService LRGlobalAccounting
 MachineLRHistory MachineLRExecution MachineServiceEvents.
Import ListNotations.
Local Open Scope Q_scope.
Lemma machine_computed_owner_block theta rho history service request period :
 0 <= theta -> lr_round_history_matches theta rho history service ->
 lr_pending_arrival request=lr_service_clock service ->
 lr_pending_current (lr_pending_partition_step rho (lr_stream_selected_state rho history) request)=Some period ->
 lr_round_block_equiv
 (lr_busy_extend rho (lr_service_block service) (lr_service_clock service) (lr_pending_size request))
 (lr_pending_period_block period).
Proof.
 intros Htheta [Hclock Hblock] Harrival Hperiod.
 eapply lr_round_block_equiv_trans.
 - apply lr_round_busy_extend_equiv; exact Hblock.
 - pose proof (lr_pending_extended_block theta rho (lr_stream_selected_state rho history) request
   Htheta ltac:(rewrite Harrival; exact Hclock)) as Hcomputed.
   rewrite Harrival in Hcomputed. unfold lr_pending_step_block in Hcomputed.
   rewrite Hperiod in Hcomputed. exact Hcomputed.
Qed.
Theorem machine_selected_owner_prefix_accounting theta rho history service request start size delivered :
 0 <= theta -> lr_round_history_matches theta rho history service ->
 lr_pending_arrival request=lr_service_clock service ->
 map lr_pending_id (history++[request])=seq start (length(history++[request])) ->
 (forall r,In r (history++[request]) -> size(lr_pending_id r)=lr_pending_size r) ->
 indexed_global_accounting size delivered -> indexed_global_fifo size delivered ->
 exists earlier,
 In (earlier++[request]) (map lr_pending_period_requests (lr_pending_partition rho (history++[request]))) /\
 lr_busy_work (lr_busy_extend rho (lr_service_block service) (lr_service_clock service) (lr_pending_size request)) ==
 unit_work size (map lr_pending_id earlier++[lr_pending_id request]) /\
 unit_accounting size delivered (map lr_pending_id earlier++[lr_pending_id request]) /\
 unit_fifo size delivered (map lr_pending_id earlier++[lr_pending_id request]).
Proof.
 intros Htheta Hhistory Harrival Hids Hsizes Ha Hfifo.
 destruct (lr_pending_step_current rho (lr_stream_selected_state rho history) request)
 as [period [earlier [Hcurrent [Hrequests Hin]]]].
 assert (Hpart: In period (lr_pending_partition rho (history++[request]))).
 { unfold lr_pending_partition. rewrite lr_pending_partition_fold_app.
   cbn [lr_pending_partition_fold]. exact Hin. }
 pose proof (machine_computed_owner_block _ _ _ _ _ _ Htheta Hhistory Harrival Hcurrent) as [_ Hwork].
 destruct (pending_period_global_accounting rho (history++[request]) period start size delivered Hids Hpart Ha Hfifo)
 as [Haccount Hordered].
 rewrite Hrequests,map_app in Haccount,Hordered; cbn [map] in Haccount,Hordered.
 exists earlier; split.
 - rewrite <-Hrequests. apply in_map; exact Hpart.
 - split; [|split; assumption].
 change (lr_busy_work (lr_busy_extend rho (lr_service_block service) (lr_service_clock service) (lr_pending_size request)) ==
 lr_event_work (lr_pending_period_requests period)) in Hwork.
 rewrite Hrequests in Hwork.
 assert (Hmap: map lr_pending_id earlier++[lr_pending_id request]=map lr_pending_id (earlier++[request])) by (rewrite map_app; reflexivity).
 rewrite Hmap.
 rewrite (machine_history_indexed_work (earlier++[request]) size); [exact Hwork|].
 intros r Hr. apply Hsizes.
 destruct (pending_period_segment _ _ _ Hpart) as [before [after Hsplit]].
 rewrite Hsplit; apply in_or_app; right; apply in_or_app; left.
 rewrite Hrequests; exact Hr.
Qed.
Theorem machine_selected_owner_accounting theta rho history service request start size delivered :
 0 <= theta -> lr_round_history_matches theta rho history service ->
 lr_pending_arrival request=lr_service_clock service ->
 map lr_pending_id (history++[request])=seq start (length(history++[request])) ->
 (forall r,In r (history++[request]) -> size(lr_pending_id r)=lr_pending_size r) ->
 indexed_global_accounting size delivered -> indexed_global_fifo size delivered ->
 exists earlier,
 lr_busy_work (lr_busy_extend rho (lr_service_block service) (lr_service_clock service) (lr_pending_size request)) ==
 unit_work size (map lr_pending_id earlier++[lr_pending_id request]) /\
 unit_accounting size delivered (map lr_pending_id earlier++[lr_pending_id request]) /\
 unit_fifo size delivered (map lr_pending_id earlier++[lr_pending_id request]).
Proof.
 intros Ht Hh Hr Hi Hs Ha Hf.
 destruct (machine_selected_owner_prefix_accounting _ _ _ _ _ _ _ _ Ht Hh Hr Hi Hs Ha Hf)
 as [earlier [_ Haccount]]. exists earlier; exact Haccount.
Qed.
Print Assumptions machine_selected_owner_accounting.

From WcetProof Require Import MachineRoundCore CfgRound MemoryPipelineRound.
Theorem cfg_lr_emission_extends_indices program parameters theta rho state core service requests events final last finish next prepared request :
 cfg_lr_trace program parameters theta rho state core service requests events final last finish ->
 cfg_prepare program parameters final last=RoundCoreSuccess(next,prepared) ->
 machine_service_request (lr_service_clock finish) prepared=Some request ->
 map lr_pending_id (requests++[request])=seq (round_core_next_request core) (length(requests++[request])).
Proof.
 intros Htrace Hprepare Hr.
 destruct (cfg_lr_request_indices _ _ _ _ _ _ _ _ _ _ _ _ Htrace) as [Hids Hnext].
 apply indexed_append_fresh; [exact Hids|].
 rewrite (proj1 (cfg_service_request_identity _ _ _ _ _ _ _ _ Hprepare Hr)); exact Hnext.
Qed.
Theorem memory_lr_emission_extends_indices program parameters theta rho state core service requests events final last finish next prepared request :
 memory_lr_trace program parameters theta rho state core service requests events final last finish ->
 memory_pipeline_prepare program parameters final last=RoundCoreSuccess(next,prepared) ->
 machine_service_request (lr_service_clock finish) prepared=Some request ->
 map lr_pending_id (requests++[request])=seq (round_core_next_request core) (length(requests++[request])).
Proof.
 intros Htrace Hprepare Hr.
 destruct (memory_lr_request_indices _ _ _ _ _ _ _ _ _ _ _ _ Htrace) as [Hids Hnext].
 apply indexed_append_fresh; [exact Hids|].
 rewrite (proj1 (memory_service_request_identity _ _ _ _ _ _ _ _ Hprepare Hr)); exact Hnext.
Qed.
Print Assumptions cfg_lr_emission_extends_indices.
Print Assumptions memory_lr_emission_extends_indices.

From WcetProof Require Import MachineLRRequestSizes.

(* The history, identity order and size correspondence follow from execution.
   Only the resource's global accounting laws remain supplied here. *)
Theorem cfg_lr_initialized_owner_accounting program parameters theta rho state core
 requests events final last finish next prepared request delivered :
 0 <= theta ->
 cfg_lr_trace program parameters theta rho state core (lr_service_initial theta)
 requests events final last finish ->
 cfg_prepare program parameters final last=RoundCoreSuccess(next,prepared) ->
 machine_service_request (lr_service_clock finish) prepared=Some request ->
 indexed_global_accounting (fun _ => round_core_model_request_size parameters) delivered ->
 indexed_global_fifo (fun _ => round_core_model_request_size parameters) delivered ->
 exists earlier,
 lr_busy_work (lr_busy_extend rho (lr_service_block finish) (lr_service_clock finish) (lr_pending_size request)) ==
 unit_work (fun _ => round_core_model_request_size parameters) (map lr_pending_id earlier++[lr_pending_id request]) /\
 unit_accounting (fun _ => round_core_model_request_size parameters) delivered (map lr_pending_id earlier++[lr_pending_id request]) /\
 unit_fifo (fun _ => round_core_model_request_size parameters) delivered (map lr_pending_id earlier++[lr_pending_id request]).
Proof.
 intros Htheta Htrace Hp Hr Ha Hfifo.
 eapply machine_selected_owner_accounting with (history:=requests) (start:=round_core_next_request core).
 - exact Htheta.
 - eapply machine_lr_initial_history; eauto.
 - exact (proj2 (cfg_service_request_identity _ _ _ _ _ _ _ _ Hp Hr)).
 - eapply cfg_lr_emission_extends_indices; eauto.
 - eapply cfg_lr_extended_sizes; eauto.
 - exact Ha.
 - exact Hfifo.
Qed.
Print Assumptions cfg_lr_initialized_owner_accounting.

(* The history, identity order and size correspondence follow from execution.
   Only the resource's global accounting laws remain supplied here. *)
Theorem memory_lr_initialized_owner_accounting program parameters theta rho state core
 requests events final last finish next prepared request delivered :
 0 <= theta ->
 memory_lr_trace program parameters theta rho state core (lr_service_initial theta)
 requests events final last finish ->
 memory_pipeline_prepare program parameters final last=RoundCoreSuccess(next,prepared) ->
 machine_service_request (lr_service_clock finish) prepared=Some request ->
 indexed_global_accounting (fun _ => round_core_model_request_size parameters) delivered ->
 indexed_global_fifo (fun _ => round_core_model_request_size parameters) delivered ->
 exists earlier,
 lr_busy_work (lr_busy_extend rho (lr_service_block finish) (lr_service_clock finish) (lr_pending_size request)) ==
 unit_work (fun _ => round_core_model_request_size parameters) (map lr_pending_id earlier++[lr_pending_id request]) /\
 unit_accounting (fun _ => round_core_model_request_size parameters) delivered (map lr_pending_id earlier++[lr_pending_id request]) /\
 unit_fifo (fun _ => round_core_model_request_size parameters) delivered (map lr_pending_id earlier++[lr_pending_id request]).
Proof.
 intros Htheta Htrace Hp Hr Ha Hfifo.
 eapply machine_selected_owner_accounting with (history:=requests) (start:=round_core_next_request core).
 - exact Htheta.
 - eapply machine_lr_initial_history; eauto.
 - exact (proj2 (memory_service_request_identity _ _ _ _ _ _ _ _ Hp Hr)).
 - eapply memory_lr_emission_extends_indices; eauto.
 - eapply memory_lr_extended_sizes; eauto.
 - exact Ha.
 - exact Hfifo.
Qed.
Print Assumptions memory_lr_initialized_owner_accounting.
