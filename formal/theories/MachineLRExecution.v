(* SPDX-License-Identifier: BSD-3-Clause
   LR decoration of the existing executable preparation relation. Neither
   instruction effects nor arbitration are reimplemented. Completion existence
   from indexed pending service remains a separate obligation. *)
From Stdlib Require Import List QArith Arith Lia Lqa.
From WcetProof Require Import MachineRoundCore LRPendingEvents LRSemantics
 MachineServiceEvents LRCalculatedTiming CfgRound MemoryPipelineRound.
Import ListNotations.
Local Open Scope Q_scope.
Section Execution.
Context {Architecture:Type}.
Variable prepare : Architecture -> machine_round_core ->
 machine_round_result (Architecture * machine_round_prepared).
Variables theta rho : Q.
Definition emitted_requests clock prepared :=
 match machine_service_request clock prepared with Some request=>[request] |None=>[] end.
Inductive machine_lr_trace : Architecture -> machine_round_core -> lr_service_state ->
 list lr_pending_request -> list lr_service_event ->
 Architecture -> machine_round_core -> lr_service_state -> Prop :=
| MachineLRNil state core service : machine_lr_trace state core service [] [] state core service
| MachineLRCons state core service next prepared middle requests events final last finish :
 prepare state core=RoundCoreSuccess(next,prepared) ->
 lr_service_step theta rho (machine_service_event prepared) service middle ->
 machine_lr_trace next (machine_round_prepared_after prepared) middle requests events final last finish ->
 machine_lr_trace state core service
 (emitted_requests (lr_service_clock service) prepared ++ requests)
 (machine_service_event prepared::events) final last finish.
Theorem machine_lr_service_projection state core service requests events final last finish :
 machine_lr_trace state core service requests events final last finish ->
 lr_service_run theta rho events service finish.
Proof. intro H; induction H; [constructor|econstructor; eauto]. Qed.
Theorem machine_lr_timing_bound state core service requests events final last finish envelope bound :
 0 <= theta -> 0 < rho ->
 machine_lr_trace state core service requests events final last finish ->
 lr_service_envelope theta rho service <= envelope ->
 lr_calculated_charges (theta,rho) events (lr_service_clock service,envelope) <= bound ->
 lr_service_clock finish-lr_service_clock service <= bound.
Proof.
 intros Ht Hr Htrace He Hb. eapply lr_actual_run_calculated_bound; eauto.
 eapply machine_lr_service_projection; exact Htrace.
Qed.
Theorem machine_lr_clock_monotone state core service requests events final last finish :
 machine_lr_trace state core service requests events final last finish ->
 lr_service_clock service <= lr_service_clock finish.
Proof.
 intro Htrace; induction Htrace; [apply Qle_refl|].
 pose proof (lr_service_step_clock_advances _ _ _ _ _ H0). lra.
Qed.
Theorem machine_lr_arrival_bounds state core service requests events final last finish :
 machine_lr_trace state core service requests events final last finish ->
 Forall (fun request => lr_service_clock service <= lr_pending_arrival request /\
   lr_pending_arrival request <= lr_service_clock finish) requests.
Proof.
 intro Htrace; induction Htrace; [constructor|].
 pose proof (lr_service_step_clock_advances _ _ _ _ _ H0) as Hadvance.
 pose proof (machine_lr_clock_monotone _ _ _ _ _ _ _ _ Htrace) as Htail.
 assert (Hrest: Forall (fun request => lr_service_clock service <= lr_pending_arrival request /\
   lr_pending_arrival request <= lr_service_clock finish) requests).
 { eapply Forall_impl; [|exact IHHtrace]. intros request [Ha Hb]; split; lra. }
 unfold emitted_requests,machine_service_request.
 destruct (machine_round_prepared_request prepared); simpl; [constructor; [simpl; split; lra|exact Hrest]|exact Hrest].
Qed.
Hypothesis prepare_counter : forall state core next prepared,
 prepare state core=RoundCoreSuccess(next,prepared) -> machine_service_counter core prepared.
Hypothesis prepare_identity : forall state core next prepared clock request,
 prepare state core=RoundCoreSuccess(next,prepared) ->
 machine_service_request clock prepared=Some request -> lr_pending_id request=round_core_next_request core.
Theorem machine_lr_request_indices state core service requests events final last finish :
 machine_lr_trace state core service requests events final last finish ->
 map lr_pending_id requests=seq (round_core_next_request core) (length requests) /\
 round_core_next_request last=(round_core_next_request core+length requests)%nat.
Proof.
 intro Htrace; induction Htrace.
 - simpl; split; [reflexivity|lia].
 - destruct IHHtrace as [Hids Hlast].
   pose proof (prepare_counter _ _ _ _ H) as Hcounter.
   unfold machine_service_counter in Hcounter.
   unfold emitted_requests,machine_service_request.
   destruct (machine_round_prepared_request prepared) as [request|] eqn:Hr.
   + assert (Hid: lr_pending_id request=round_core_next_request core).
     { eapply (prepare_identity _ _ _ _ (lr_service_clock service)
       (LRPendingRequest (lr_pending_id request) (lr_pending_owner request) (lr_service_clock service) (lr_pending_size request))); [exact H|].
       unfold machine_service_request; now rewrite Hr. }
     simpl in *; rewrite Hcounter in Hids,Hlast. split.
     * simpl; rewrite Hid,Hids; reflexivity.
     * lia.
   + simpl in *; rewrite Hcounter in Hids,Hlast; split; assumption.
Qed.
End Execution.

Definition cfg_lr_trace program parameters := machine_lr_trace (cfg_prepare program parameters).
Definition memory_lr_trace program parameters := machine_lr_trace (memory_pipeline_prepare program parameters).
Theorem cfg_lr_request_indices program parameters theta rho state core service requests events final last finish :
 cfg_lr_trace program parameters theta rho state core service requests events final last finish ->
 map lr_pending_id requests=seq (round_core_next_request core) (length requests) /\
 round_core_next_request last=(round_core_next_request core+length requests)%nat.
Proof.
 apply machine_lr_request_indices.
 - intros; eapply cfg_prepare_service_counter; eauto.
 - intros; eapply (proj1 (cfg_service_request_identity _ _ _ _ _ _ _ _ H H0)).
Qed.
Theorem memory_lr_request_indices program parameters theta rho state core service requests events final last finish :
 memory_lr_trace program parameters theta rho state core service requests events final last finish ->
 map lr_pending_id requests=seq (round_core_next_request core) (length requests) /\
 round_core_next_request last=(round_core_next_request core+length requests)%nat.
Proof.
 apply machine_lr_request_indices.
 - intros; eapply memory_prepare_service_counter; eauto.
 - intros; eapply (proj1 (memory_service_request_identity _ _ _ _ _ _ _ _ H H0)).
Qed.
Print Assumptions machine_lr_timing_bound.
Print Assumptions cfg_lr_request_indices.
Print Assumptions memory_lr_request_indices.
