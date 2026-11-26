(* SPDX-License-Identifier: BSD-3-Clause
   Progress combines unchanged preparation with derived LR completion.
   No nonterminal state is dropped or treated as an empty successor set. *)
From Stdlib Require Import List QArith Sorting.Permutation.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 AssemblyMemoryCFG Invariant MachineRoundCore CollectingTimedRound
 CfgRound CfgLocalClosure CfgLocalTiming CfgFetchAddresses CfgTaskAdmission
 MemoryPipelineRound MemoryPipelineClosure MemoryPipelineTiming MemoryPipelineFetch
 MemoryPipelineAdmission MemoryPipelineProgress
 MachineServiceEvents MachineLRExecution MachineLRObserved MachineLRPaths MachineLRRealization
 LRSemantics CfgLRFlow CfgLRCountProjection MachineLRRequestSizes
 RoundRobinResource RoundRobinMachineService MachineRoundRobin.
Import ListNotations.
Local Open Scope Q_scope.


Definition cfg_rr_trace p := machine_rr_trace
 (cfg_prepare (cfg_local_program p) (cfg_local_model p))
 (fun state:order_state=>cfg_local_program p (order_pc state)<>None).
Definition memory_rr_trace p := machine_rr_trace
 (memory_pipeline_prepare (memory_local_program p) (memory_local_model p))
 (fun state=>memory_cfg_image (memory_local_program p) (order_pc(fst state))<>None).

Theorem cfg_rr_trace_projects p units others target population beginning labels events state resource :
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size (cfg_local_model p)=rr_qnat units ->
 cfg_rr_trace p units others target beginning (rr_machine_initial population) labels events state resource ->
 exists finish,cfg_lr_observed_trace p (rr_machine_theta population) (rr_machine_rho population)
 beginning (lr_service_initial(rr_machine_theta population)) labels events state finish /\
 machine_rr_corresponds population resource finish.
Proof.
 intros Hu Hnd Hin Hsize Htrace.
 eapply machine_rr_trace_projects; try eassumption; [|apply machine_rr_initial_corresponds].
 intros architecture core next prepared Hp request Hr.
 rewrite (cfg_prepare_request_size _ _ _ _ _ _ _ Hp Hr); exact Hsize.
Qed.

Theorem memory_rr_trace_projects p units others target population beginning labels events state resource :
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size (memory_local_model p)=rr_qnat units ->
 memory_rr_trace p units others target beginning (rr_machine_initial population) labels events state resource ->
 exists finish,memory_lr_observed_trace p (rr_machine_theta population) (rr_machine_rho population)
 beginning (lr_service_initial(rr_machine_theta population)) labels events state finish /\
 machine_rr_corresponds population resource finish.
Proof.
 intros Hu Hnd Hin Hsize Htrace.
 eapply machine_rr_trace_projects; try eassumption; [|apply machine_rr_initial_corresponds].
 intros architecture core next prepared Hp request Hr.
 rewrite (memory_pipeline_prepare_request_size _ _ _ _ _ _ _ Hp Hr); exact Hsize.
Qed.
From WcetProof Require Import CfgServiceRealization MemoryPipelineService MemoryPipelineOldest.
Theorem cfg_rr_initialized_nonterminal_successor p units others target population model file entry zero signed unsigned
 labels events state resource :
 let beginning := (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) in
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size (cfg_local_model p)=rr_qnat units ->
 cfg_supported_source_image (cfg_local_program p) ->
 cfg_rr_trace p units others target beginning (rr_machine_initial population) labels events state resource ->
 cfg_local_program p (order_pc(fst state))<>None ->
 exists label more after finish,cfg_rr_trace p units others target state resource [label] more after finish.
Proof.
 cbn zeta; intros Hu Hnd Hin Hsize Himage Htrace Hpresent.
 destruct (cfg_rr_trace_projects _ _ _ _ _ _ _ _ _ _ Hu Hnd Hin Hsize Htrace) as [service [Hplain [_ [_ [_ Hpop]]]]].
 destruct (cfg_lr_count_projection _ _ _ _ _ _ _ _ _ Hplain 0) as [clock Hlocal].
 pose proof (cfg_completed_trace_erases _ _ _ _ _ _ _ _ _
 (cfg_running_trace_completed _ _ _ _ _ _ _ _ _ Hlocal)) as Hrun.
 destruct (cfg_initialized_update_progress _ _ _ _ _ _ _ _ _ Himage Hrun) as [next [prepared Hp]].
 destruct state as [architecture core]; simpl in *.
 exists (machine_local_prepared_label prepared).
 eapply machine_rr_prepared_progress; eauto.
Qed.
Theorem memory_rr_initialized_nonterminal_successor p units others target population model file entry zero signed unsigned memory
 valueEvidence labels events state resource :
 let beginning := ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry) in
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size (memory_local_model p)=rr_qnat units ->
 memory_supported_source_image (memory_local_program p) ->
 check_invariant (memory_cfg_ops (memory_local_program p)) tt valueEvidence=true ->
 memory_cfg_gamma (memory_cfg_entry (memory_local_program p)) (fst beginning) ->
 memory_rr_trace p units others target beginning (rr_machine_initial population) labels events state resource ->
 memory_cfg_image (memory_local_program p) (order_pc(fst(fst state)))<>None ->
 exists label more after finish,memory_rr_trace p units others target state resource [label] more after finish.
Proof.
 cbn zeta; intros Hu Hnd Hin Hsize Himage Hcheck Hvalue Htrace Hpresent.
 destruct (memory_rr_trace_projects _ _ _ _ _ _ _ _ _ _ Hu Hnd Hin Hsize Htrace) as [service [Hplain [_ [_ [_ Hpop]]]]].
 destruct (memory_lr_count_projection _ _ _ _ _ _ _ _ _ Hplain 0) as [clock Hlocal].
 pose proof (memory_completed_trace_erases _ _ _ _ _ _ _ _ _
 (memory_running_trace_completed _ _ _ _ _ _ _ _ _ Hlocal)) as Hrun.
 destruct (memory_checked_prefix_value_coverage _ _ _ _ _ Hcheck Hvalue Hrun)
 as [a [outputs [Ha [Hg Ho]]]].
 destruct (memory_initialized_update_progress _ _ _ _ _ _ _ _ _ _ _ _ Himage Hrun Ha Hg Ho)
 as [next [prepared Hp]].
 destruct state as [architecture core]; simpl in *.
 exists (machine_local_prepared_label prepared).
 eapply machine_rr_prepared_progress; eauto.
Qed.
