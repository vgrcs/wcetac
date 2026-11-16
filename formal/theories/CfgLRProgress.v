(* SPDX-License-Identifier: BSD-3-Clause
   Progress combines unchanged preparation with derived LR completion.
   No nonterminal state is dropped or treated as an empty successor set. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 AssemblyMemoryCFG Invariant MachineRoundCore CollectingTimedRound
 CfgRound CfgLocalClosure CfgLocalTiming CfgFetchAddresses CfgTaskAdmission
 MemoryPipelineRound MemoryPipelineClosure MemoryPipelineTiming MemoryPipelineFetch
 MemoryPipelineAdmission MemoryPipelineProgress
 MachineServiceEvents MachineLRExecution MachineLRObserved MachineLRPaths MachineLRRealization
 LRSemantics CfgLRFlow CfgLRCountProjection.
Import ListNotations.
Local Open Scope Q_scope.

Theorem cfg_lr_preparation_completes program parameters theta rho initial initialcore
 delivered departure requests events state core service next prepared :
 0<=theta -> 0<rho ->
 machine_path_resource (cfg_prepare program parameters) theta rho initial initialcore
 (round_core_model_request_size parameters) delivered departure ->
 cfg_lr_trace program parameters theta rho initial initialcore (lr_service_initial theta)
 requests events state core service ->
 cfg_prepare program parameters state core=RoundCoreSuccess(next,prepared) ->
 exists middle,lr_service_step theta rho (machine_service_event prepared) service middle.
Proof.
 intros Ht Hr [Ha Hfifo Hresource] Htrace Hp.
 destruct (machine_service_request (lr_service_clock service) prepared) as [request|] eqn:Hrequest.
 - destruct (Hresource _ _ _ _ _ _ _ _ Htrace Hp Hrequest) as [Hs [Hd [Hu Hc]]].
   destruct (cfg_lr_next_fetch_realized _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
   Ht Hr Htrace Hp Hrequest Ha Hfifo Hs Hd Hu Hc) as [finish [_ [_ Hstep]]].
   inversion Hstep; subst.
   match goal with Hprep:cfg_prepare _ _ _ _=RoundCoreSuccess _ |- _ =>
    rewrite Hp in Hprep; inversion Hprep; subst end.
   eexists; eassumption.
 - assert (He:machine_service_event prepared=LRServiceIdle).
   { unfold machine_service_request in Hrequest; unfold machine_service_event.
     destruct (machine_round_prepared_request prepared); [discriminate|reflexivity]. }
   rewrite He; eexists; constructor.
Qed.

Theorem cfg_lr_prepared_observed_successor p theta rho initial initialcore delivered departure
 labels events state core service next prepared :
 0<=theta -> 0<rho ->
 machine_path_resource (cfg_prepare (cfg_local_program p) (cfg_local_model p))
 theta rho initial initialcore
 (round_core_model_request_size (cfg_local_model p)) delivered departure ->
 cfg_lr_observed_trace p theta rho (initial,initialcore) (lr_service_initial theta)
 labels events (state,core) service ->
 cfg_local_program p (order_pc state)<>None ->
 cfg_prepare (cfg_local_program p) (cfg_local_model p) state core=RoundCoreSuccess(next,prepared) ->
 exists more after finish,cfg_lr_observed_trace p theta rho (state,core) service
 [machine_local_prepared_label prepared] more after finish.
Proof.
 intros Ht Hr Hresource Htrace Hpresent Hp.
 destruct (machine_lr_observed_projects _ _ _ _ _ _ _ _ _ _ Htrace) as [requests [serviceEvents Hprojection]].
 destruct (cfg_lr_preparation_completes _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
 Ht Hr Hresource Hprojection Hp) as [middle Hservice].
 exists (machine_round_prepared_events prepared),(next,machine_round_prepared_after prepared),middle.
 rewrite <-(app_nil_r (machine_round_prepared_events prepared)).
 econstructor; [exact Hpresent|exact Hp|exact Hservice|constructor].
Qed.

Theorem memory_lr_preparation_completes program parameters theta rho initial initialcore
 delivered departure requests events state core service next prepared :
 0<=theta -> 0<rho ->
 machine_path_resource (memory_pipeline_prepare program parameters) theta rho initial initialcore
 (round_core_model_request_size parameters) delivered departure ->
 memory_lr_trace program parameters theta rho initial initialcore (lr_service_initial theta)
 requests events state core service ->
 memory_pipeline_prepare program parameters state core=RoundCoreSuccess(next,prepared) ->
 exists middle,lr_service_step theta rho (machine_service_event prepared) service middle.
Proof.
 intros Ht Hr [Ha Hfifo Hresource] Htrace Hp.
 destruct (machine_service_request (lr_service_clock service) prepared) as [request|] eqn:Hrequest.
 - destruct (Hresource _ _ _ _ _ _ _ _ Htrace Hp Hrequest) as [Hs [Hd [Hu Hc]]].
   destruct (memory_lr_next_fetch_realized _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
   Ht Hr Htrace Hp Hrequest Ha Hfifo Hs Hd Hu Hc) as [finish [_ [_ Hstep]]].
   inversion Hstep; subst.
   match goal with Hprep:memory_pipeline_prepare _ _ _ _=RoundCoreSuccess _ |- _ =>
    rewrite Hp in Hprep; inversion Hprep; subst end.
   eexists; eassumption.
 - assert (He:machine_service_event prepared=LRServiceIdle).
   { unfold machine_service_request in Hrequest; unfold machine_service_event.
     destruct (machine_round_prepared_request prepared); [discriminate|reflexivity]. }
   rewrite He; eexists; constructor.
Qed.

Theorem memory_lr_prepared_observed_successor p theta rho initial initialcore delivered departure
 labels events state core service next prepared :
 0<=theta -> 0<rho ->
 machine_path_resource (memory_pipeline_prepare (memory_local_program p) (memory_local_model p))
 theta rho initial initialcore
 (round_core_model_request_size (memory_local_model p)) delivered departure ->
 memory_lr_observed_trace p theta rho (initial,initialcore) (lr_service_initial theta)
 labels events (state,core) service ->
 memory_cfg_image (memory_local_program p) (order_pc (fst state))<>None ->
 memory_pipeline_prepare (memory_local_program p) (memory_local_model p) state core=RoundCoreSuccess(next,prepared) ->
 exists more after finish,memory_lr_observed_trace p theta rho (state,core) service
 [machine_local_prepared_label prepared] more after finish.
Proof.
 intros Ht Hr Hresource Htrace Hpresent Hp.
 destruct (machine_lr_observed_projects _ _ _ _ _ _ _ _ _ _ Htrace) as [requests [serviceEvents Hprojection]].
 destruct (memory_lr_preparation_completes _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
 Ht Hr Hresource Hprojection Hp) as [middle Hservice].
 exists (machine_round_prepared_events prepared),(next,machine_round_prepared_after prepared),middle.
 rewrite <-(app_nil_r (machine_round_prepared_events prepared)).
 econstructor; [exact Hpresent|exact Hp|exact Hservice|constructor].
Qed.

From WcetProof Require Import CfgServiceRealization MemoryPipelineService MemoryPipelineOldest.
Theorem cfg_lr_initialized_nonterminal_successor p theta rho model file entry zero signed unsigned
 delivered departure labels events state service :
 let beginning := (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) in
 0<=theta -> 0<rho ->
 cfg_supported_source_image (cfg_local_program p) ->
 machine_path_resource (cfg_prepare (cfg_local_program p) (cfg_local_model p))
 theta rho (fst beginning) (snd beginning)
 (round_core_model_request_size (cfg_local_model p)) delivered departure ->
 cfg_lr_observed_trace p theta rho beginning (lr_service_initial theta) labels events state service ->
 cfg_local_program p (order_pc(fst state))<>None ->
 exists label more after finish,cfg_lr_observed_trace p theta rho state service [label] more after finish.
Proof.
 cbn zeta; intros Ht Hr Himage Hresource Htrace Hpresent.
 destruct (cfg_lr_count_projection _ _ _ _ _ _ _ _ _ Htrace 0) as [clock Hlocal].
 pose proof (cfg_completed_trace_erases _ _ _ _ _ _ _ _ _
 (cfg_running_trace_completed _ _ _ _ _ _ _ _ _ Hlocal)) as Hrun.
 destruct (cfg_initialized_update_progress _ _ _ _ _ _ _ _ _ Himage Hrun) as [next [prepared Hp]].
 destruct state as [architecture core]; simpl in *.
 exists (machine_local_prepared_label prepared).
 eapply cfg_lr_prepared_observed_successor; eauto.
Qed.

Theorem memory_lr_initialized_nonterminal_successor p theta rho model file entry zero signed unsigned memory
 valueEvidence delivered departure labels events state service :
 let beginning := ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry) in
 0<=theta -> 0<rho ->
 memory_supported_source_image (memory_local_program p) ->
 check_invariant (memory_cfg_ops (memory_local_program p)) tt valueEvidence=true ->
 memory_cfg_gamma (memory_cfg_entry (memory_local_program p)) (fst beginning) ->
 machine_path_resource (memory_pipeline_prepare (memory_local_program p) (memory_local_model p))
 theta rho (fst beginning) (snd beginning)
 (round_core_model_request_size (memory_local_model p)) delivered departure ->
 memory_lr_observed_trace p theta rho beginning (lr_service_initial theta) labels events state service ->
 memory_cfg_image (memory_local_program p) (order_pc(fst(fst state)))<>None ->
 exists label more after finish,memory_lr_observed_trace p theta rho state service [label] more after finish.
Proof.
 cbn zeta; intros Ht Hr Himage Hcheck Hvalue Hresource Htrace Hpresent.
 destruct (memory_lr_count_projection _ _ _ _ _ _ _ _ _ Htrace 0) as [clock Hlocal].
 pose proof (memory_completed_trace_erases _ _ _ _ _ _ _ _ _
 (memory_running_trace_completed _ _ _ _ _ _ _ _ _ Hlocal)) as Hrun.
 destruct (memory_checked_prefix_value_coverage _ _ _ _ _ Hcheck Hvalue Hrun)
 as [a [outputs [Ha [Hg Ho]]]].
 destruct (memory_initialized_update_progress _ _ _ _ _ _ _ _ _ _ _ _ Himage Hrun Ha Hg Ho)
 as [next [prepared Hp]].
 destruct state as [architecture core]; simpl in *.
 exists (machine_local_prepared_label prepared).
 eapply memory_lr_prepared_observed_successor; eauto.
Qed.
