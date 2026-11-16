(* SPDX-License-Identifier: BSD-3-Clause
   Immutable invariant coverage selects graph edges for executable LR rounds.
   Reuse graph labels and checked capacities; no local-service assumption. *)
From Stdlib Require Import List Bool QArith.
From WcetProof Require Import Invariant InvariantCoveragePositions MachineRoundCore
 CollectingFinite CollectingRound CollectingTimedRound LocalRoundTiming
 CfgRound CfgCollecting CfgLocalClosure CfgCheckedInvariant CfgTimingCoverage CfgTimingPaths
 AssemblyMemoryCFG MemoryPipelineRound MemoryPipelineCollecting MemoryPipelineClosure
 MemoryPipelineInvariant MemoryPipelineTimingCoverage MemoryPipelineTimingPaths
 MachineServiceEvents LRSemantics LRResidualTiming CfgLRTiming MemoryLRTiming LRLabelCharges.
Import ListNotations.
Local Open Scope Q_scope.

Lemma cfg_prepared_labelled_contains p a outputs state core next prepared :
 cfg_normalized_gamma a (state,core) ->
 cfg_local_timing_successors p a=Some outputs ->
 cfg_concrete_terminal p (state,core)=false ->
 cfg_prepare (cfg_local_program p) (cfg_local_model p) state core=RoundCoreSuccess(next,prepared) ->
 exists output,In output outputs /\
 cfg_normalized_gamma (fst output) (next,machine_round_prepared_after prepared) /\
 snd output=machine_local_prepared_label prepared.
Proof.
 intros Hg Ho Hrunning Hp.
 unfold cfg_local_timing_successors in Ho.
 pose proof (@cfg_terminal_same p a (state,core) Hg) as Hterminal.
 rewrite Hrunning in Hterminal; setoid_rewrite Hterminal in Ho.
 destruct (acfg_prepare _ _ _ _) as [prepareds|reason] eqn:Ha; [|discriminate].
 inversion Ho; subst outputs.
 destruct (cfg_prepared_timing_contains p a prepareds _ _ _ _ Hg Ha Hp)
 as [output [Hin [Hgamma Hlabel]]].
 exists (cfg_timing_annotation p output,collecting_prepared_label (snd output)).
 split; [apply in_map_iff; exists output; split; [reflexivity|exact Hin]|].
 split; assumption.
Qed.

Theorem cfg_checked_prepared_timing_edge p evidence source a state core next prepared :
 cfg_local_check p evidence=true -> bounded_annotation evidence source=Some a ->
 cfg_normalized_gamma a (state,core) ->
 cfg_concrete_terminal p (state,core)=false ->
 cfg_prepare (cfg_local_program p) (cfg_local_model p) state core=RoundCoreSuccess(next,prepared) ->
 exists target upper,
 cfg_timing_edge p evidence source target (machine_local_prepared_label prepared) /\
 bounded_annotation evidence target=Some upper /\
 cfg_normalized_gamma upper (next,machine_round_prepared_after prepared).
Proof.
 intros Hcheck Hsource Hgamma Hrunning Hp.
 pose proof (@check_invariant_row unit cfg_annotation (cfg_local_interface p) tt evidence source
 Hcheck (@bounded_annotation_some cfg_annotation evidence source a Hsource)) as Hrow.
 unfold check_annotation in Hrow; rewrite Hsource in Hrow.
 destruct (coverage_at evidence source) as [refs|] eqn:Hrefs; [|discriminate].
 apply andb_true_iff in Hrow as [_ Hrow].
 change (match cfg_local_successors p a with
 | Some outputs=>check_coverage cfg_annotation_included evidence outputs refs
 | None=>false end=true) in Hrow.
 rewrite <-cfg_timing_successor_projection in Hrow.
 destruct (cfg_local_timing_successors p a) as [outputs|] eqn:Houtputs; [|discriminate].
 simpl in Hrow.
 destruct (cfg_prepared_labelled_contains p a outputs state core next prepared
 Hgamma Houtputs Hrunning Hp) as [output [Hin [Hg Hl]]].
 destruct (@checked_labelled_coverage_selected cfg_annotation local_round_label cfg_annotation_included
 evidence outputs refs output Hrow Hin) as [target [upper [Hpair [Hupper Hinclude]]]].
 exists target,upper; split.
 - exists a,outputs,refs,output,upper; repeat split; assumption.
 - split; [exact Hupper|]. eapply cfg_normalized_inclusion; [exact Hinclude|exact Hg].
Qed.

Lemma memory_prepared_labelled_contains p a outputs state core next prepared :
 memory_cfg_admitted (memory_local_program p) (fst a)=true ->
 memory_normalized_gamma a (state,core) ->
 memory_local_timing_successors p a=Some outputs ->
 memory_concrete_terminal p (state,core)=false ->
 memory_pipeline_prepare (memory_local_program p) (memory_local_model p) state core=RoundCoreSuccess(next,prepared) ->
 exists output,In output outputs /\
 memory_normalized_gamma (fst output) (next,machine_round_prepared_after prepared) /\
 snd output=machine_local_prepared_label prepared.
Proof.
 intros Had Hg Ho Hrunning Hp.
 unfold memory_local_timing_successors in Ho.
 pose proof (@memory_terminal_same p a (state,core) Hg) as Hterminal.
 rewrite Hrunning in Hterminal; setoid_rewrite Hterminal in Ho.
 destruct (amemory_prepare _ _ _ _) as [prepareds|reason] eqn:Ha; [|discriminate].
 inversion Ho; subst outputs.
 destruct (memory_prepared_timing_contains p a prepareds _ _ _ _ Had Hg Ha Hp)
 as [output [Hin [Hgamma Hlabel]]].
 exists (memory_timing_annotation p output,collecting_prepared_label (snd output)).
 split; [apply in_map_iff; exists output; split; [reflexivity|exact Hin]|].
 split; assumption.
Qed.

Theorem memory_checked_prepared_timing_edge p evidence source a state core next prepared :
 memory_local_check p evidence=true -> bounded_annotation evidence source=Some a ->
 memory_normalized_gamma a (state,core) ->
 memory_concrete_terminal p (state,core)=false ->
 memory_pipeline_prepare (memory_local_program p) (memory_local_model p) state core=RoundCoreSuccess(next,prepared) ->
 exists target upper,
 memory_timing_edge p evidence source target (machine_local_prepared_label prepared) /\
 bounded_annotation evidence target=Some upper /\
 memory_normalized_gamma upper (next,machine_round_prepared_after prepared).
Proof.
 intros Hcheck Hsource Hgamma Hrunning Hp.
 pose proof (@check_invariant_row unit memory_annotation (memory_local_interface p) tt evidence source
 Hcheck (@bounded_annotation_some memory_annotation evidence source a Hsource)) as Hrow.
 unfold check_annotation in Hrow; rewrite Hsource in Hrow.
 destruct (coverage_at evidence source) as [refs|] eqn:Hrefs; [|discriminate].
 apply andb_true_iff in Hrow as [Had Hrow].
 apply andb_true_iff in Had as [Had _].
 change (match memory_local_successors p a with
 | Some outputs=>check_coverage memory_annotation_included evidence outputs refs
 | None=>false end=true) in Hrow.
 rewrite <-memory_timing_successor_projection in Hrow.
 destruct (memory_local_timing_successors p a) as [outputs|] eqn:Houtputs; [|discriminate].
 simpl in Hrow.
 destruct (memory_prepared_labelled_contains p a outputs state core next prepared
 Had Hgamma Houtputs Hrunning Hp) as [output [Hin [Hg Hl]]].
 destruct (@checked_labelled_coverage_selected memory_annotation local_round_label memory_annotation_included
 evidence outputs refs output Hrow Hin) as [target [upper [Hpair [Hupper Hinclude]]]].
 exists target,upper; split.
 - exists a,outputs,refs,output,upper; repeat split; assumption.
 - split; [exact Hupper|]. eapply memory_normalized_inclusion; [exact Hinclude|exact Hg].
Qed.

From Stdlib Require Import Lqa.
From WcetProof Require Import Flow CfgFlowBinding MemoryPipelineFlowBinding.

Theorem cfg_checked_lr_edge_charge p evidence theta rho g project dimensions source a
 state core next prepared service finish origin :
 0<=theta -> 0<rho ->
 cfg_local_check p evidence=true ->
 cfg_flow_binding_ok p evidence
 (lr_label_delay theta rho (round_core_model_request_size (cfg_local_model p)))
 g project dimensions=true ->
 bounded_annotation evidence source=Some a ->
 cfg_normalized_gamma a (state,core) ->
 cfg_concrete_terminal p (state,core)=false ->
 cfg_prepare (cfg_local_program p) (cfg_local_model p) state core=RoundCoreSuccess(next,prepared) ->
 lr_residual_gamma theta rho origin 0 service ->
 lr_service_step theta rho (machine_service_event prepared) service finish ->
 exists target upper dimension,
 bounded_annotation evidence target=Some upper /\
 cfg_normalized_gamma upper (next,machine_round_prepared_after prepared) /\
 (dimension<flow_size g)%nat /\
 flow_source (flow_edge_at g dimension)=project source /\
 flow_target (flow_edge_at g dimension)=project target /\
 lr_residual_gamma theta rho (origin+inject_Z(flow_cost(flow_edge_at g dimension))) 0 finish.
Proof.
 intros Ht Hr Hcheck Hflow Hsource Hg Hrunning Hp Htime Hservice.
 destruct (cfg_checked_prepared_timing_edge _ _ _ _ _ _ _ _ Hcheck Hsource Hg Hrunning Hp)
 as [target [upper [Hedge [Hupper Hafter]]]].
 destruct (cfg_timing_edge_flow _ _ _ _ _ _ _ _ _ Hflow Hedge)
 as [dimension [Hdim [Hs [Htarget Hcost]]]].
 pose proof (lr_residual_zero_step _ _ _ _ _ _ Ht Hr Htime Hservice) as Hfinish.
 rewrite (cfg_prepared_service_event _ _ _ _ _ _ Hp) in Hfinish.
 unfold lr_residual_gamma in Hfinish.
 rewrite lr_label_charge_exact in Hfinish by exact Ht.
 exists target,upper,dimension.
 split; [exact Hupper|]. split; [exact Hafter|].
 split; [exact Hdim|]. split; [exact Hs|]. split; [exact Htarget|].
 unfold lr_residual_gamma; destruct Hfinish; split; lra.
Qed.

Theorem memory_checked_lr_edge_charge p evidence theta rho g project dimensions source a
 state core next prepared service finish origin :
 0<=theta -> 0<rho ->
 memory_local_check p evidence=true ->
 memory_flow_binding_ok p evidence
 (lr_label_delay theta rho (round_core_model_request_size (memory_local_model p)))
 g project dimensions=true ->
 bounded_annotation evidence source=Some a ->
 memory_normalized_gamma a (state,core) ->
 memory_concrete_terminal p (state,core)=false ->
 memory_pipeline_prepare (memory_local_program p) (memory_local_model p) state core=RoundCoreSuccess(next,prepared) ->
 lr_residual_gamma theta rho origin 0 service ->
 lr_service_step theta rho (machine_service_event prepared) service finish ->
 exists target upper dimension,
 bounded_annotation evidence target=Some upper /\
 memory_normalized_gamma upper (next,machine_round_prepared_after prepared) /\
 (dimension<flow_size g)%nat /\
 flow_source (flow_edge_at g dimension)=project source /\
 flow_target (flow_edge_at g dimension)=project target /\
 lr_residual_gamma theta rho (origin+inject_Z(flow_cost(flow_edge_at g dimension))) 0 finish.
Proof.
 intros Ht Hr Hcheck Hflow Hsource Hg Hrunning Hp Htime Hservice.
 destruct (memory_checked_prepared_timing_edge _ _ _ _ _ _ _ _ Hcheck Hsource Hg Hrunning Hp)
 as [target [upper [Hedge [Hupper Hafter]]]].
 destruct (memory_timing_edge_flow _ _ _ _ _ _ _ _ _ Hflow Hedge)
 as [dimension [Hdim [Hs [Htarget Hcost]]]].
 pose proof (lr_residual_zero_step _ _ _ _ _ _ Ht Hr Htime Hservice) as Hfinish.
 rewrite (memory_pipeline_prepared_service_event _ _ _ _ _ _ Hp) in Hfinish.
 unfold lr_residual_gamma in Hfinish.
 rewrite lr_label_charge_exact in Hfinish by exact Ht.
 exists target,upper,dimension.
 split; [exact Hupper|]. split; [exact Hafter|].
 split; [exact Hdim|]. split; [exact Hs|]. split; [exact Htarget|].
 unfold lr_residual_gamma; destruct Hfinish; split; lra.
Qed.
