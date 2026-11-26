(* SPDX-License-Identifier: BSD-3-Clause
   Resource departures -> existing coherent LR observations -> checked CFG.
   No LR step, schedule, endpoint bound or graph path is assumed of the raw
   execution. Resource guarantees remain explicit and independent of evidence. *)
From Stdlib Require Import List Bool QArith Lqa.
From WcetProof Require Import Invariant Flow AssemblyOrderSemantics MachineRoundCore CollectingTimedRound LocalRoundTiming
 LRPendingEvents LRSemantics LRResidualTiming LRLabelCharges LRIndexedPendingStep
 LRIndexedDeparture MachineResourceTrace MachineServiceEvents MachineLRExecution
 MachineLRHistory MachineLROwnerAccounting MachineLRRequestSizes MachineLRRealization MachineLRCoherent
 MachineLRCoherentObserved CfgRound CfgLocalClosure CfgCheckedInvariant
 CfgLocalTiming CfgExecutionCoverage CfgTimingPaths CfgFlowBinding CfgLRGraph
 CfgLRFlow CfgLRCountProjection CfgLRCoherentProgress CfgLRTiming MachineLRObserved.
Import ListNotations.
Local Open Scope Q_scope.

Theorem cfg_resource_round_service program parameters theta rho initial initialcore
 delivered departure requests events state core service next prepared middle :
 0<=theta -> 0<rho ->
 machine_coherent_resource (cfg_prepare program parameters) theta rho departure
 initial initialcore (round_core_model_request_size parameters) delivered ->
 machine_lr_coherent_trace (cfg_prepare program parameters) theta rho departure
 initial initialcore (lr_service_initial theta) requests events state core service ->
 cfg_prepare program parameters state core=RoundCoreSuccess(next,prepared) ->
 machine_resource_round rho departure service prepared middle ->
 lr_service_step theta rho (machine_service_event prepared) service middle.
Proof.
 intros Ht Hr [Ha Hfifo Hresource] Hprefix Hp Hround.
 pose proof (machine_lr_coherent_projects _ _ _ _ _ _ _ _ _ _ _ _ Hprefix) as Hplain.
 unfold machine_resource_round in Hround.
 destruct (machine_service_request (lr_service_clock service) prepared) as [request|] eqn:Hrequest.
 - destruct Hround as [finish [Hdeparture ->]].
   destruct (Hresource _ _ _ _ _ _ _ _ Hprefix Hp Hrequest) as [Hs [Hd [Hu Hc]]].
   assert (Hsize:round_core_model_request_size parameters=lr_pending_size request).
   { destruct (machine_resource_request_origin _ _ _ Hrequest)
     as [emitted [He [_ [_ [_ [Hsize _]]]]]].
     rewrite Hsize; symmetry; eapply cfg_prepare_request_size; eauto. }
   assert (Hcontract:exists earlier,indexed_pending_contract theta rho service earlier
     (lr_pending_id request) [] (fun _=>round_core_model_request_size parameters) delivered departure).
   { eapply machine_derived_pending_contract with (history:=requests)
     (start:=round_core_next_request initialcore); try eassumption.
     - eapply lr_service_run_preserves_work.
       + eapply machine_lr_service_projection; exact Hplain.
       + apply lr_service_initial_work_nonnegative.
     - eapply machine_lr_initial_history; eauto.
     - exact (proj2 (cfg_service_request_identity _ _ _ _ _ _ _ _ Hp Hrequest)).
     - eapply cfg_lr_emission_extends_indices; eauto.
     - eapply cfg_lr_extended_sizes; eauto. }
   destruct Hcontract as [earlier Hcontract].
   pose proof (indexed_contract_departure_step _ _ _ _ _ _ _ _ _ _ Hcontract Hdeparture) as Hstep.
   simpl in Hstep; rewrite Hsize in Hstep.
   destruct (machine_resource_request_origin _ _ _ Hrequest)
     as [emitted [He [_ [_ [_ [_ [Hevent _]]]]]]].
   rewrite Hevent; exact Hstep.
 - subst middle.
   assert (He:machine_service_event prepared=LRServiceIdle).
   { unfold machine_service_request in Hrequest; unfold machine_service_event.
     destruct (machine_round_prepared_request prepared); [discriminate|reflexivity]. }
   rewrite He; constructor.
Qed.

Definition cfg_resource_trace p :=
 machine_resource_trace (cfg_prepare (cfg_local_program p) (cfg_local_model p))
 (fun state:order_state=>cfg_local_program p (order_pc state)<>None).

Theorem cfg_resource_trace_coherent p theta rho delivered departure beginning initial
 labels events after finish :
 0<=theta -> 0<rho ->
 cfg_resource_trace p rho departure beginning initial labels events after finish ->
 initial=lr_service_initial theta ->
 machine_coherent_resource (cfg_prepare (cfg_local_program p) (cfg_local_model p))
 theta rho departure (fst beginning) (snd beginning)
 (round_core_model_request_size (cfg_local_model p)) delivered ->
 cfg_lr_coherent_observed p theta rho departure beginning initial labels events after finish.
Proof.
 intros Ht Hr Htrace; induction Htrace; intros Hinitial Hresource.
 - constructor.
 - pose proof (IHHtrace Hinitial Hresource) as Hcoherent.
   destruct (machine_coherent_observed_resource _ _ _ _ _ _ _ _ _ _ _ Hcoherent)
     as [requests [serviceEvents Hprefix]].
   assert (Hservice:lr_service_step theta rho (machine_service_event prepared) service middle).
   { eapply cfg_resource_round_service; try eassumption.
     rewrite <-Hinitial; exact Hprefix. }
   econstructor; eauto using machine_resource_round_matches.
Qed.

(* All three representations are paired at this same successful preparation. *)
Theorem cfg_resource_round_graph p evidence theta rho delivered departure beginning
 requests events state core service next prepared middle source a :
 0<=theta -> 0<rho ->
 machine_coherent_resource (cfg_prepare (cfg_local_program p) (cfg_local_model p))
 theta rho departure (fst beginning) (snd beginning)
 (round_core_model_request_size (cfg_local_model p)) delivered ->
 machine_lr_coherent_trace (cfg_prepare (cfg_local_program p) (cfg_local_model p))
 theta rho departure (fst beginning) (snd beginning) (lr_service_initial theta)
 requests events state core service ->
 cfg_local_check p evidence=true -> bounded_annotation evidence source=Some a ->
 cfg_normalized_gamma a (state,core) -> cfg_concrete_terminal p (state,core)=false ->
 cfg_prepare (cfg_local_program p) (cfg_local_model p) state core=RoundCoreSuccess(next,prepared) ->
 machine_resource_round rho departure service prepared middle ->
 lr_service_step theta rho (machine_service_event prepared) service middle /\
 exists target upper,
 cfg_timing_edge p evidence source target (machine_local_prepared_label prepared) /\
 bounded_annotation evidence target=Some upper /\
 cfg_normalized_gamma upper (next,machine_round_prepared_after prepared).
Proof.
 intros Ht Hr Hresource Hprefix Hcheck Ha Hg Hrunning Hp Hround.
 split.
 - eapply cfg_resource_round_service; eauto.
 - eapply cfg_checked_prepared_timing_edge; eauto.
Qed.

(* Expose the existing flow interface, including its cumulative envelope
   invariant. Counts/capacities and LP evidence are intentionally absent. *)
Theorem cfg_resource_to_flow p evidence theta rho delivered departure g project dimensions
 beginning labels events after finish source a counts charge :
 0<=theta -> 0<rho ->
 machine_coherent_resource (cfg_prepare (cfg_local_program p) (cfg_local_model p))
 theta rho departure (fst beginning) (snd beginning)
 (round_core_model_request_size (cfg_local_model p)) delivered ->
 cfg_resource_trace p rho departure beginning (lr_service_initial theta) labels events after finish ->
 cfg_local_check p evidence=true ->
 cfg_flow_binding_ok p evidence
 (lr_label_delay theta rho (round_core_model_request_size (cfg_local_model p))) g project dimensions=true ->
 bounded_annotation evidence source=Some a -> cfg_normalized_gamma a beginning ->
 flow_prefix g (project source) counts charge ->
 lr_residual_gamma theta rho charge 0 (lr_service_initial theta) ->
 exists target upper finalCounts finalCharge,
 bounded_annotation evidence target=Some upper /\ cfg_normalized_gamma upper after /\
 flow_prefix g (project target) finalCounts finalCharge /\
 lr_residual_gamma theta rho finalCharge 0 finish /\
 (forall i,finalCounts i<=counts i+inject_Z(Z.of_nat(length labels))).
Proof.
 intros Ht Hr Hresource Htrace Hcheck Hbinding Ha Hg Hflow Htime.
 pose proof (cfg_resource_trace_coherent _ _ _ _ _ _ _ _ _ _ _ Ht Hr Htrace eq_refl Hresource) as Hcoherent.
 eapply cfg_lr_trace_flow; try eassumption.
 eapply machine_coherent_observed_projects; exact Hcoherent.
Qed.

Print Assumptions cfg_resource_round_service.
Print Assumptions cfg_resource_trace_coherent.
Print Assumptions cfg_resource_round_graph.
Print Assumptions cfg_resource_to_flow.

Lemma cfg_observed_service_labels p theta rho before service labels events after finish :
 cfg_lr_observed_trace p theta rho before service labels events after finish ->
 lr_service_run theta rho
 (map (cfg_lr_label_event (round_core_model_request_size (cfg_local_model p))) labels) service finish.
Proof.
 intro H; induction H; [constructor|].
 simpl; econstructor; [|exact IHmachine_lr_observed_trace].
 rewrite <-(cfg_prepared_service_event _ _ _ _ _ _ H0); exact H1.
Qed.

Theorem cfg_resource_to_cfg p evidence theta rho delivered departure g project dimensions
 beginning labels events after finish :
 0<=theta -> 0<rho ->
 machine_coherent_resource (cfg_prepare (cfg_local_program p) (cfg_local_model p))
 theta rho departure (fst beginning) (snd beginning)
 (round_core_model_request_size (cfg_local_model p)) delivered ->
 cfg_resource_trace p rho departure beginning (lr_service_initial theta) labels events after finish ->
 cfg_local_check p evidence=true ->
 cfg_flow_binding_ok p evidence
 (lr_label_delay theta rho (round_core_model_request_size (cfg_local_model p))) g project dimensions=true ->
 cfg_normalized_gamma (cfg_local_entry p) beginning ->
 exists target upper counts charge requests serviceEvents,
 cfg_lr_coherent_observed p theta rho departure beginning (lr_service_initial theta) labels events after finish /\
 machine_lr_coherent_trace (cfg_prepare (cfg_local_program p) (cfg_local_model p))
 theta rho departure (fst beginning) (snd beginning) (lr_service_initial theta)
 requests serviceEvents (fst after) (snd after) finish /\
 map lr_pending_id requests=seq (round_core_next_request (snd beginning)) (length requests) /\
 cfg_timing_path p evidence (entry_reference evidence) labels target /\
 bounded_annotation evidence target=Some upper /\ cfg_normalized_gamma upper after /\
 flow_prefix g (project target) counts charge /\
 lr_service_clock finish<=
 local_round_charge_sum (lr_label_delay theta rho (round_core_model_request_size (cfg_local_model p))) labels /\
 local_round_charge_sum (lr_label_delay theta rho (round_core_model_request_size (cfg_local_model p))) labels<=charge.
Proof.
 intros Ht Hr Hresource Htrace Hcheck Hbinding Hg.
 pose proof (cfg_resource_trace_coherent _ _ _ _ _ _ _ _ _ _ _ Ht Hr Htrace eq_refl Hresource) as Hcoherent.
 pose proof (machine_coherent_observed_projects _ _ _ _ _ _ _ _ _ _ _ Hcoherent) as Hplain.
 destruct (machine_coherent_observed_resource _ _ _ _ _ _ _ _ _ _ _ Hcoherent)
   as [requests [serviceEvents Hrequests]].
 pose proof (machine_lr_coherent_projects _ _ _ _ _ _ _ _ _ _ _ _ Hrequests) as HrequestTrace.
 pose proof (proj1 (cfg_lr_request_indices _ _ _ _ _ _ _ _ _ _ _ _ HrequestTrace)) as Hids.
 assert (Hinitial:=Hcheck); unfold cfg_local_check,check_invariant in Hinitial.
 destruct (bounded_annotation evidence (entry_reference evidence)) as [entry|] eqn:He; [|discriminate].
 apply andb_true_iff in Hinitial as [Hinclude _].
 assert (Hentry:cfg_normalized_gamma entry beginning).
 { eapply cfg_normalized_inclusion; eauto. }
 destruct (cfg_lr_count_projection _ _ _ _ _ _ _ _ _ Hplain 0) as [last Hlocal].
 destruct (cfg_checked_trace_timing_path _ _ _ _ _ _ _ _ _ _ _ Hcheck He Hentry Hlocal)
   as [target [upper [Hpath [Hu Hafter]]]].
 destruct (cfg_initial_timing_path_flow _ _ _ _ _ _ _ _ Hbinding Hpath)
   as [counts [charge [Hflow Hcharge]]].
 pose proof (cfg_observed_service_labels _ _ _ _ _ _ _ _ _ Hplain) as Hrun.
 pose proof (lr_zero_run_contains _ _ _ _ _ Ht Hr Hrun 0 (lr_residual_initial theta rho)) as [Hclock Henv].
 rewrite lr_label_charge_sum_exact in Hclock by exact Ht.
 exists target,upper,counts,charge,requests,serviceEvents.
 split; [exact Hcoherent|]. split; [exact Hrequests|]. split; [exact Hids|].
 split; [exact Hpath|]. split; [exact Hu|]. split; [exact Hafter|].
 split; [exact Hflow|]. split; [lra|exact Hcharge].
Qed.
Print Assumptions cfg_observed_service_labels.
Print Assumptions cfg_resource_to_cfg.
