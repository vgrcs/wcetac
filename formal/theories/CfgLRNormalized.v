(* SPDX-License-Identifier: BSD-3-Clause
   Initialized blocking LR profile: accumulated calculated time is external
   to CFG invariants. Zero residual is an inductive envelope upper bound,
   not equality with concrete history or a per-response bound. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import MachineRoundCore CollectingFinite CollectingRound
 CollectingTimedRound CfgCollecting CfgLocalClosure CfgCheckedInvariant CfgRound
 CfgTimingCoverage CfgLRTiming LRResidualTiming LRSemantics
 MemoryPipelineCollecting MemoryPipelineRound MemoryPipelineClosure
 MemoryPipelineInvariant MemoryPipelineTimingCoverage MemoryLRTiming AssemblyMemoryCFG.
Import ListNotations.
Local Open Scope Q_scope.

Definition cfg_lr_zero_successors p theta rho a :=
 option_map (map (fun output=>(fst output,
 lr_residual_charge theta rho 0
 (cfg_lr_label_event (round_core_model_request_size (cfg_local_model p)) (snd output)))))
 (cfg_local_timing_successors p a).

Theorem cfg_lr_zero_successors_contains p theta rho a outputs state core service origin next prepared finish :
 0<=theta -> 0<rho ->
 cfg_normalized_gamma a (state,core) ->
 lr_residual_gamma theta rho origin 0 service ->
 cfg_lr_zero_successors p theta rho a=Some outputs ->
 cfg_concrete_terminal p (state,core)=false ->
 cfg_prepare (cfg_local_program p) (cfg_local_model p) state core=RoundCoreSuccess(next,prepared) ->
 lr_service_step theta rho (MachineServiceEvents.machine_service_event prepared) service finish ->
 exists output,In output outputs /\
 cfg_normalized_gamma (fst output) (next,machine_round_prepared_after prepared) /\
 lr_residual_gamma theta rho (origin+snd output) 0 finish.
Proof.
 intros Ht Hr Hg Htime Ho Hrunning Hp Hservice.
 unfold cfg_lr_zero_successors,cfg_local_timing_successors in Ho.
 pose proof (@cfg_terminal_same p a (state,core) Hg) as Hterminal.
 rewrite Hrunning in Hterminal. setoid_rewrite Hterminal in Ho.
 destruct (acfg_prepare _ _ _ _) as [prepareds|reason] eqn:Ha; [|discriminate].
 inversion Ho; subst outputs; clear Ho.
 destruct (cfg_prepared_timing_contains p a prepareds _ _ _ _ Hg Ha Hp)
 as [output [Hin [Hgamma Hlabel]]].
 exists (cfg_timing_annotation p output,
 lr_residual_charge theta rho 0
 (cfg_lr_label_event (round_core_model_request_size (cfg_local_model p))
 (collecting_prepared_label (snd output)))).
 split.
 - apply in_map_iff. exists (cfg_timing_annotation p output,collecting_prepared_label (snd output)); split; [reflexivity|].
   apply in_map_iff. exists output; split; [reflexivity|exact Hin].
 - split; [exact Hgamma|].
   simpl; rewrite Hlabel,<-(cfg_prepared_service_event _ _ _ _ _ _ Hp).
   eapply lr_residual_zero_step; eauto.
Qed.

Definition memory_lr_zero_successors p theta rho a :=
 option_map (map (fun output=>(fst output,
 lr_residual_charge theta rho 0
 (cfg_lr_label_event (round_core_model_request_size (memory_local_model p)) (snd output)))))
 (memory_local_timing_successors p a).

Theorem memory_lr_zero_successors_contains p theta rho a outputs state core service origin next prepared finish :
 0<=theta -> 0<rho ->
 memory_cfg_admitted (memory_local_program p) (fst a)=true ->
 memory_normalized_gamma a (state,core) ->
 lr_residual_gamma theta rho origin 0 service ->
 memory_lr_zero_successors p theta rho a=Some outputs ->
 memory_concrete_terminal p (state,core)=false ->
 memory_pipeline_prepare (memory_local_program p) (memory_local_model p) state core=RoundCoreSuccess(next,prepared) ->
 lr_service_step theta rho (MachineServiceEvents.machine_service_event prepared) service finish ->
 exists output,In output outputs /\
 memory_normalized_gamma (fst output) (next,machine_round_prepared_after prepared) /\
 lr_residual_gamma theta rho (origin+snd output) 0 finish.
Proof.
 intros Ht Hr Had Hg Htime Ho Hrunning Hp Hservice.
 unfold memory_lr_zero_successors,memory_local_timing_successors in Ho.
 pose proof (@memory_terminal_same p a (state,core) Hg) as Hterminal.
 rewrite Hrunning in Hterminal. setoid_rewrite Hterminal in Ho.
 destruct (amemory_prepare _ _ _ _) as [prepareds|reason] eqn:Ha; [|discriminate].
 inversion Ho; subst outputs; clear Ho.
 destruct (memory_prepared_timing_contains p a prepareds _ _ _ _ Had Hg Ha Hp)
 as [output [Hin [Hgamma Hlabel]]].
 exists (memory_timing_annotation p output,
 lr_residual_charge theta rho 0
 (cfg_lr_label_event (round_core_model_request_size (memory_local_model p))
 (collecting_prepared_label (snd output)))).
 split.
 - apply in_map_iff. exists (memory_timing_annotation p output,collecting_prepared_label (snd output)); split; [reflexivity|].
   apply in_map_iff. exists output; split; [reflexivity|exact Hin].
 - split; [exact Hgamma|].
   simpl; rewrite Hlabel,<-(memory_pipeline_prepared_service_event _ _ _ _ _ _ Hp).
   eapply lr_residual_zero_step; eauto.
Qed.

Theorem cfg_lr_zero_successor_projection p theta rho a :
 option_map (map (fun output=>Some(fst output))) (cfg_lr_zero_successors p theta rho a)=
 cfg_local_successors p a.
Proof.
 rewrite <-cfg_timing_successor_projection.
 unfold cfg_lr_zero_successors.
 destruct (cfg_local_timing_successors p a); simpl; [rewrite map_map; reflexivity|reflexivity].
Qed.
Theorem memory_lr_zero_successor_projection p theta rho a :
 option_map (map (fun output=>Some(fst output))) (memory_lr_zero_successors p theta rho a)=
 memory_local_successors p a.
Proof.
 rewrite <-memory_timing_successor_projection.
 unfold memory_lr_zero_successors.
 destruct (memory_local_timing_successors p a); simpl; [rewrite map_map; reflexivity|reflexivity].
Qed.
