(* SPDX-License-Identifier: BSD-3-Clause
   Application of unchanged LR component checks to operational RR executions.
   Parameters are derived from the independent client population. Resource
   completion is proved; no global-history or pending-service premise remains. *)
From Stdlib Require Import List Bool ZArith QArith Relation_Operators Sorting.Permutation Lia.
From WcetProof Require Import RegisterIdentity Invariant Flow FlowArray
 AssemblyValueSemantics AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderInvariant
 AssemblyOrderPotential AssemblyOrderTermination AssemblyOrderProgress
 AssemblyMemoryCFG AssemblyMemoryPotential AssemblyMemoryProgress
 MachineRoundCore CfgRound CfgLocalClosure CfgCheckedInvariant CfgFetchAddresses CfgTaskAdmission
 CfgMaximalExecution CfgBoundComposition MemoryPipelineRound MemoryPipelineClosure
 MemoryPipelineInvariant MemoryPipelineAdmission MemoryPipelineFetch MemoryPipelineMaximal MemoryPipelineBound
 LRSemantics MachineLRPaths MachineLRInfinite LRLabelCharges CfgLRFlow
 CfgRoundCapacity CfgLRCountProjection CfgLRMaximal CfgLRTerminalBound CfgLRNoInfinite CfgLRBound
 RoundRobinResource RoundRobinMachineService MachineRoundRobin CfgRoundRobinProgress CfgRoundRobinMaximal.
Import ListNotations.
Local Open Scope Q_scope.
Theorem cfg_rr_checked_finite_maximal_bound p evidence units others target population g witness project dimensions
 file entry zero signed unsigned initial rows sites terms offsets upper ranks cap
 labels events after resource :
 let beginning := (OrderState (LoopState entry file zero) signed unsigned,
 machine_round_initial (cfg_local_model p) file entry) in
 cfg_lr_bound_components_check p evidence (rr_machine_theta population) (rr_machine_rho population) g witness project dimensions
 initial rows sites terms offsets upper ranks cap=true ->
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size(cfg_local_model p)=rr_qnat units ->
 cfg_supported_source_image (cfg_local_program p) ->
 order_gamma initial (fst beginning) -> cfg_normalized_gamma (cfg_local_entry p) beginning ->
 cfg_rr_trace p units others target beginning (rr_machine_initial population) labels events after resource ->
 cfg_rr_finite_maximal p units others target after resource ->
 cfg_finished_at (cfg_local_program p) (cfg_local_exit p) after /\ rr_qnat(rr_machine_now resource)<=flow_claimed witness.
Proof.
 cbn zeta; intros Hcheck Hu Hnd Hin Hrequest Hsupported Hv Hg Htrace Hmaximal.
 unfold cfg_lr_bound_components_check in Hcheck; apply andb_true_iff in Hcheck as [Hparameters Hcheck].
 destruct (lr_parameters_validb_sound _ _ _ Hparameters) as [Ht [Hr Hsize]].
 destruct (cfg_bound_components_checked _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcheck)
 as [Hi [Hb [Hcount [Hcaps Hlp]]]].
 assert (Hvalue:order_check (cfg_local_program p) (cfg_local_exit p) initial rows=true).
 { unfold order_total_check in Hcount; apply andb_true_iff in Hcount as [Hpotential _].
   eapply order_checked_values; exact Hpotential. }
 assert (Hfinished:cfg_finished_at (cfg_local_program p) (cfg_local_exit p) after).
 { exact (cfg_rr_finite_maximal_is_exit p units others target population (cfg_local_model p)
 file entry zero signed unsigned initial rows labels events after resource
 Hu Hnd Hin Hrequest Hsupported Hvalue Hv Htrace Hmaximal). }
 destruct (cfg_rr_trace_projects _ _ _ _ _ _ _ _ _ _ Hu Hnd Hin Hrequest Htrace) as [finish [Hplain [Hclock Hrelation]]].
 split; [exact Hfinished|]. rewrite <-Hclock.
 eapply (cfg_lr_terminal_bound_indexed p evidence (rr_machine_theta population) (rr_machine_rho population) g witness project dimensions
 (cfg_local_model p) file entry zero signed unsigned initial rows sites terms offsets upper ranks cap);
 try eassumption; [apply rt_refl|apply cfg_finished_is_concrete_terminal; exact Hfinished].
Qed.

Theorem memory_rr_checked_finite_maximal_bound p evidence units others target population g witness project dimensions
 file entry zero signed unsigned memory valueEvidence sites terms offsets upper ranks cap
 labels events after resource :
 let beginning := ((OrderState (LoopState entry file zero) signed unsigned,memory),
 machine_round_initial (memory_local_model p) file entry) in
 memory_lr_bound_components_check p evidence (rr_machine_theta population) (rr_machine_rho population) g witness project dimensions
 valueEvidence sites terms offsets upper ranks cap=true ->
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size(memory_local_model p)=rr_qnat units ->
 memory_supported_source_image (memory_local_program p) ->
 memory_cfg_gamma (memory_cfg_entry (memory_local_program p)) (fst beginning) ->
 memory_normalized_gamma (memory_local_entry p) beginning ->
 memory_rr_trace p units others target beginning (rr_machine_initial population) labels events after resource ->
 memory_rr_finite_maximal p units others target after resource ->
 memory_finished_at (memory_local_program p) after /\ rr_qnat(rr_machine_now resource)<=flow_claimed witness.
Proof.
 cbn zeta; intros Hcheck Hu Hnd Hin Hrequest Hsupported Hv Hg Htrace Hmaximal.
 unfold memory_lr_bound_components_check in Hcheck; apply andb_true_iff in Hcheck as [Hparameters Hcheck].
 destruct (lr_parameters_validb_sound _ _ _ Hparameters) as [Ht [Hr Hsize]].
 destruct (memory_bound_components_checked _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcheck)
 as [He [Hi [Hb [Hcount [Hcaps Hlp]]]]].
 assert (Hvalue:check_invariant (memory_cfg_ops (memory_local_program p)) tt valueEvidence=true).
 { unfold memory_total_check,memory_potential_check in Hcount; rewrite !andb_true_iff in Hcount; tauto. }
 assert (Hfinished:memory_finished_at (memory_local_program p) after).
 { exact (memory_rr_finite_maximal_is_exit p units others target population (memory_local_model p)
 file entry zero signed unsigned memory valueEvidence labels events after resource
 Hu Hnd Hin Hrequest Hsupported Hvalue Hv Htrace Hmaximal). }
 destruct (memory_rr_trace_projects _ _ _ _ _ _ _ _ _ _ Hu Hnd Hin Hrequest Htrace) as [finish [Hplain [Hclock Hrelation]]].
 split; [exact Hfinished|]. rewrite <-Hclock.
 eapply (memory_lr_terminal_bound_indexed p evidence (rr_machine_theta population) (rr_machine_rho population) g witness project dimensions
 (memory_local_model p) file entry zero signed unsigned memory valueEvidence sites terms offsets upper ranks cap);
 try eassumption; [apply rt_refl|apply memory_finished_is_concrete_terminal; assumption].
Qed.


Theorem cfg_rr_checked_no_infinite p evidence units others target population g witness project dimensions
 file entry zero signed unsigned states resources initial rows sites terms offsets upper ranks cap :
 cfg_lr_bound_components_check p evidence (rr_machine_theta population) (rr_machine_rho population) g witness project dimensions
 initial rows sites terms offsets upper ranks cap=true ->
 states 0%nat=(OrderState (LoopState entry file zero) signed unsigned,machine_round_initial (cfg_local_model p) file entry) ->
 order_gamma initial (fst(states 0%nat)) ->
 resources 0%nat=rr_machine_initial population ->
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size(cfg_local_model p)=rr_qnat units ->
 ~machine_rr_infinite (cfg_prepare (cfg_local_program p) (cfg_local_model p))
 (fun state=>cfg_local_program p (order_pc state)<>None) units others target states resources.
Proof.
 intros Hcheck Hinitial Hv Hresource Hu Hnd Hin Hsize Hinf.
 unfold cfg_lr_bound_components_check in Hcheck; apply andb_true_iff in Hcheck as [_ Hcheck].
 destruct (cfg_bound_components_checked _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcheck)
 as [_ [_ [Hcount _]]].
 destruct (machine_rr_infinite_prefix _ _ _ _ _ _ _ Hinf
 (S(cfg_total_round_capacity upper cap))) as [labels [events [Htrace Hlength]]].
 rewrite Hresource in Htrace.
 destruct (cfg_rr_trace_projects _ _ _ _ _ _ _ _ _ _ Hu Hnd Hin Hsize Htrace)
 as [finish [Hplain Hrelation]].
 assert (Hbound:(length labels<=cfg_total_round_capacity upper cap)%nat).
 { eapply cfg_lr_checked_round_capacity; try eassumption.
   rewrite Hinitial; apply rt_refl. }
 lia.
Qed.
Theorem memory_rr_checked_no_infinite p evidence units others target population g witness project dimensions
 file entry zero signed unsigned memory states resources valueEvidence sites terms offsets upper ranks cap :
 memory_lr_bound_components_check p evidence (rr_machine_theta population) (rr_machine_rho population) g witness project dimensions
 valueEvidence sites terms offsets upper ranks cap=true ->
 states 0%nat=((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial (memory_local_model p) file entry) ->
 memory_cfg_gamma (memory_cfg_entry (memory_local_program p)) (fst(states 0%nat)) ->
 resources 0%nat=rr_machine_initial population ->
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size(memory_local_model p)=rr_qnat units ->
 ~machine_rr_infinite (memory_pipeline_prepare (memory_local_program p) (memory_local_model p))
 (fun state=>memory_cfg_image (memory_local_program p) (order_pc(fst state))<>None) units others target states resources.
Proof.
 intros Hcheck Hinitial Hv Hresource Hu Hnd Hin Hsize Hinf.
 unfold memory_lr_bound_components_check in Hcheck; apply andb_true_iff in Hcheck as [_ Hcheck].
 destruct (memory_bound_components_checked _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcheck)
 as [_ [_ [_ [Hcount _]]]].
 destruct (machine_rr_infinite_prefix _ _ _ _ _ _ _ Hinf
 (S(cfg_total_round_capacity upper cap))) as [labels [events [Htrace Hlength]]].
 rewrite Hresource in Htrace.
 destruct (memory_rr_trace_projects _ _ _ _ _ _ _ _ _ _ Hu Hnd Hin Hsize Htrace)
 as [finish [Hplain Hrelation]].
 assert (Hbound:(length labels<=cfg_total_round_capacity upper cap)%nat).
 { eapply memory_lr_checked_round_capacity; try eassumption.
   rewrite Hinitial; apply rt_refl. }
 lia.
Qed.
