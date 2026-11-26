(* SPDX-License-Identifier: BSD-3-Clause
   Finite maximal LR executions end at the source exit with a drained pipeline.
   Draining is a conclusion, not an imposed control-boundary requirement. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 AssemblyOrderValues AssemblyOrderInvariant Invariant MachineRoundCore
 CfgRound CfgLocalClosure CfgLocalTiming CfgServiceRealization CfgFetchAddresses CfgTaskAdmission
 CfgSequentialCursor CfgExitCorrespondence CfgMaximalExecution
 AssemblyMemoryCFG MemoryPipelineRound MemoryPipelineClosure MemoryPipelineTiming MemoryPipelineService
 MemoryPipelineFetch MemoryPipelineRoundProgress MemoryPipelineProgress MemoryPipelineAdmission MemoryPipelineOldest MemoryPipelineSequential MemoryPipelineMaximal
 MachineLRCoherent MachineLRCoherentObserved CfgLRCoherentProgress
 MachineLRPaths LRSemantics CfgLRFlow CfgLRCountProjection CfgLRProgress.
Import ListNotations.
Local Open Scope Q_scope.
Definition cfg_coherent_finite_maximal p theta rho departure state service :=
 ~exists label events after finish,cfg_lr_coherent_observed p theta rho departure state service [label] events after finish.
Definition memory_coherent_finite_maximal p theta rho departure state service :=
 ~exists label events after finish,memory_lr_coherent_observed p theta rho departure state service [label] events after finish.

Theorem cfg_coherent_finite_maximal_is_exit p theta rho model file entry zero signed unsigned
 initial rows delivered departure labels events state service :
 let beginning := (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) in
 0<=theta -> 0<rho ->
 cfg_supported_source_image (cfg_local_program p) ->
 order_check (cfg_local_program p) (cfg_local_exit p) initial rows=true ->
 order_gamma initial (fst beginning) ->
 machine_coherent_resource (cfg_prepare (cfg_local_program p) (cfg_local_model p))
 theta rho departure (fst beginning) (snd beginning)
 (round_core_model_request_size (cfg_local_model p)) delivered ->
 cfg_lr_coherent_observed p theta rho departure beginning (lr_service_initial theta) labels events state service ->
 cfg_coherent_finite_maximal p theta rho departure state service ->
 cfg_finished_at (cfg_local_program p) (cfg_local_exit p) state.
Proof.
 cbn zeta; intros Ht Hr Himage Hcheck Hvalue Hresource Htrace Hmaximal.
 assert (Hnone:cfg_local_program p (order_pc(fst state))=None).
 { destruct (cfg_local_program p (order_pc(fst state))) eqn:Hsource; [|reflexivity].
   exfalso; apply Hmaximal; eapply cfg_coherent_initialized_nonterminal_successor; eauto; congruence. }
 pose proof (machine_coherent_observed_projects _ _ _ _ _ _ _ _ _ _ _ Htrace) as Hplain.
 destruct (cfg_lr_count_projection _ _ _ _ _ _ _ _ _ Hplain 0) as [clock Hlocal].
 pose proof (cfg_running_trace_completed _ _ _ _ _ _ _ _ _ Hlocal) as Hcompleted.
 pose proof (cfg_completed_trace_erases _ _ _ _ _ _ _ _ _ Hcompleted) as Hrun.
 pose proof (cfg_cursor_invariant_prefix _ _ _ _ Hrun (cfg_cursor_invariant_initial _ _ _ _ _ eq_refl)) as [_ [_ Hcursor]].
 pose proof (cfg_prefix_sources _ _ _ _ Hrun (cfg_initial_sources _ _ _ _)) as Hsources.
 pose proof (cfg_absent_source_has_no_pending_work _ _ _ Hcursor Hsources Hnone) as Hdrained.
 assert (Hexit:order_pc(fst state)=cfg_local_exit p).
 { eapply cfg_completed_trace_no_false_source_exit; eauto. }
 pose proof (cfg_drained_cursor_agrees _ _ _ Hcursor Hdrained) as Hagree.
 unfold cfg_finished_at; repeat split; auto; congruence.
Qed.

Theorem memory_coherent_finite_maximal_is_exit p theta rho model file entry zero signed unsigned memory
 valueEvidence delivered departure labels events state service :
 let beginning := ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry) in
 0<=theta -> 0<rho ->
 memory_supported_source_image (memory_local_program p) ->
 check_invariant (memory_cfg_ops (memory_local_program p)) tt valueEvidence=true ->
 memory_cfg_gamma (memory_cfg_entry (memory_local_program p)) (fst beginning) ->
 machine_coherent_resource (memory_pipeline_prepare (memory_local_program p) (memory_local_model p))
 theta rho departure (fst beginning) (snd beginning)
 (round_core_model_request_size (memory_local_model p)) delivered ->
 memory_lr_coherent_observed p theta rho departure beginning (lr_service_initial theta) labels events state service ->
 memory_coherent_finite_maximal p theta rho departure state service ->
 memory_finished_at (memory_local_program p) state.
Proof.
 cbn zeta; intros Ht Hr Himage Hcheck Hvalue Hresource Htrace Hmaximal.
 assert (Hnone:memory_cfg_image (memory_local_program p) (order_pc(fst(fst state)))=None).
 { destruct (memory_cfg_image (memory_local_program p) (order_pc(fst(fst state)))) eqn:Hsource; [|reflexivity].
   exfalso; apply Hmaximal; eapply memory_coherent_initialized_nonterminal_successor; eauto; congruence. }
 pose proof (machine_coherent_observed_projects _ _ _ _ _ _ _ _ _ _ _ Htrace) as Hplain.
 destruct (memory_lr_count_projection _ _ _ _ _ _ _ _ _ Hplain 0) as [clock Hlocal].
 pose proof (memory_running_trace_completed _ _ _ _ _ _ _ _ _ Hlocal) as Hcompleted.
 pose proof (memory_completed_trace_erases _ _ _ _ _ _ _ _ _ Hcompleted) as Hrun.
 destruct (memory_checked_prefix_value_coverage _ _ _ _ _ Hcheck Hvalue Hrun)
 as [a [outputs [Ha [Hg Ho]]]].
 pose proof (memory_cursor_invariant_prefix _ _ _ _ Hrun (memory_cursor_invariant_initial _ _ _ _ _ eq_refl)) as [_ [_ Hcursor]].
 pose proof (memory_prefix_sources _ _ _ _ Hrun (memory_initial_sources _ _ _ _)) as Hsources.
 pose proof (memory_absent_source_has_no_pending_work _ _ _ Hcursor Hsources Hnone) as Hdrained.
 assert (Hexit:order_pc(fst(fst state))=memory_cfg_exit (memory_local_program p)).
 { destruct (memory_cfg_outputs_progress _ _ _ _ Ha Ho Hg) as [[_ Hexit]|[next Hnext]]; [exact Hexit|].
   unfold memory_cfg_next in Hnext; setoid_rewrite Hnone in Hnext; discriminate. }
 pose proof (cfg_drained_cursor_agrees _ _ _ Hcursor Hdrained) as Hagree.
 unfold memory_finished_at; repeat split; auto.
 transitivity (order_pc(fst(fst state))); [symmetry; exact Hagree|exact Hexit].
Qed.
