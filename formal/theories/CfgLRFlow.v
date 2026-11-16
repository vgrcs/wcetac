(* SPDX-License-Identifier: BSD-3-Clause
   LR executions map to the existing checked graph. Counts and elapsed charges
   share the actual round path; capacities are still checked independently. *)
From Stdlib Require Import List QArith ZArith Lqa.
From WcetProof Require Import Invariant Flow MachineRoundCore AssemblyOrderSemantics
 CollectingTimedRound MachineLRObserved LRSemantics LRResidualTiming LRLabelCharges
 CfgRound CfgLocalClosure CfgCheckedInvariant CfgExecutionCoverage CfgTimingCoverage
 CfgFlowBinding CfgFlowCapacity CfgLRGraph
 AssemblyMemoryCFG MemoryPipelineRound MemoryPipelineClosure MemoryPipelineInvariant
 MemoryPipelineTimingCoverage MemoryPipelineFlowBinding.
Import ListNotations.
Local Open Scope Q_scope.

Definition cfg_lr_observed_trace p :=
 machine_lr_observed_trace (cfg_prepare (cfg_local_program p) (cfg_local_model p))
 (fun state:order_state=>cfg_local_program p (order_pc state)<>None).

Theorem cfg_lr_trace_flow p evidence theta rho g project dimensions before service labels observations after finish :
 0<=theta -> 0<rho ->
 cfg_local_check p evidence=true ->
 cfg_flow_binding_ok p evidence
 (lr_label_delay theta rho (round_core_model_request_size (cfg_local_model p))) g project dimensions=true ->
 cfg_lr_observed_trace p theta rho before service labels observations after finish ->
 forall source a counts charge,
 bounded_annotation evidence source=Some a ->
 cfg_normalized_gamma a before ->
 flow_prefix g (project source) counts charge ->
 lr_residual_gamma theta rho charge 0 service ->
 exists target upper finalCounts finalCharge,
 bounded_annotation evidence target=Some upper /\
 cfg_normalized_gamma upper after /\
 flow_prefix g (project target) finalCounts finalCharge /\
 lr_residual_gamma theta rho finalCharge 0 finish /\
 (forall i,finalCounts i<=counts i+inject_Z(Z.of_nat(length labels))).
Proof.
 intros Ht Hr Hcheck Hbinding Htrace.
 induction Htrace as [state service|state core service next prepared middle labels events final finish
 Hpresent Hp Hservice Htrace IH]; intros source a counts charge Hsource Hg Hflow Htime.
 - exists source,a,counts,charge.
   split; [exact Hsource|]. split; [exact Hg|]. split; [exact Hflow|]. split; [exact Htime|].
   intro i; change (counts i<=counts i+0); lra.
 - assert (Hrunning:cfg_concrete_terminal p (state,core)=false).
   { apply cfg_present_source_not_terminal; exact Hpresent. }
   destruct (cfg_checked_lr_edge_charge _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
   Ht Hr Hcheck Hbinding Hsource Hg Hrunning Hp Htime Hservice)
   as [target [upper [dimension [Hupper [Hafter [Hdim [Hs [Htarget Hnexttime]]]]]]]].
   assert (Hnextflow:flow_prefix g (project target)
   (fun i=>counts i+flow_delta dimension i)
   (charge+inject_Z(flow_cost(flow_edge_at g dimension)))).
   { rewrite <-Htarget. apply FlowStep; [exact Hdim|rewrite Hs; exact Hflow]. }
   destruct (IH _ _ _ _ Hupper Hafter Hnextflow Hnexttime)
   as [last [lastAnnotation [finalCounts [finalCharge [Ha [Hgamma [Hf [Htimefinal Hcounts]]]]]]]].
   exists last,lastAnnotation,finalCounts,finalCharge.
   split; [exact Ha|]. split; [exact Hgamma|]. split; [exact Hf|]. split; [exact Htimefinal|].
   intro i; specialize (Hcounts i).
   pose proof (cfg_flow_delta_at_most_one dimension i).
   simpl length; rewrite cfg_inject_length_succ; lra.
Qed.

Definition memory_lr_observed_trace p :=
 machine_lr_observed_trace (memory_pipeline_prepare (memory_local_program p) (memory_local_model p))
 (fun state:memory_cfg_state=>memory_cfg_image (memory_local_program p) (order_pc (fst state))<>None).

Theorem memory_lr_trace_flow p evidence theta rho g project dimensions before service labels observations after finish :
 0<=theta -> 0<rho ->
 memory_local_check p evidence=true ->
 memory_flow_binding_ok p evidence
 (lr_label_delay theta rho (round_core_model_request_size (memory_local_model p))) g project dimensions=true ->
 memory_lr_observed_trace p theta rho before service labels observations after finish ->
 forall source a counts charge,
 bounded_annotation evidence source=Some a ->
 memory_normalized_gamma a before ->
 flow_prefix g (project source) counts charge ->
 lr_residual_gamma theta rho charge 0 service ->
 exists target upper finalCounts finalCharge,
 bounded_annotation evidence target=Some upper /\
 memory_normalized_gamma upper after /\
 flow_prefix g (project target) finalCounts finalCharge /\
 lr_residual_gamma theta rho finalCharge 0 finish /\
 (forall i,finalCounts i<=counts i+inject_Z(Z.of_nat(length labels))).
Proof.
 intros Ht Hr Hcheck Hbinding Htrace.
 induction Htrace as [state service|state core service next prepared middle labels events final finish
 Hpresent Hp Hservice Htrace IH]; intros source a counts charge Hsource Hg Hflow Htime.
 - exists source,a,counts,charge.
   split; [exact Hsource|]. split; [exact Hg|]. split; [exact Hflow|]. split; [exact Htime|].
   intro i; change (counts i<=counts i+0); lra.
 - assert (Hrunning:memory_concrete_terminal p (state,core)=false).
   { apply memory_present_source_not_terminal; exact Hpresent. }
   destruct (memory_checked_lr_edge_charge _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
   Ht Hr Hcheck Hbinding Hsource Hg Hrunning Hp Htime Hservice)
   as [target [upper [dimension [Hupper [Hafter [Hdim [Hs [Htarget Hnexttime]]]]]]]].
   assert (Hnextflow:flow_prefix g (project target)
   (fun i=>counts i+flow_delta dimension i)
   (charge+inject_Z(flow_cost(flow_edge_at g dimension)))).
   { rewrite <-Htarget. apply FlowStep; [exact Hdim|rewrite Hs; exact Hflow]. }
   destruct (IH _ _ _ _ Hupper Hafter Hnextflow Hnexttime)
   as [last [lastAnnotation [finalCounts [finalCharge [Ha [Hgamma [Hf [Htimefinal Hcounts]]]]]]]].
   exists last,lastAnnotation,finalCounts,finalCharge.
   split; [exact Ha|]. split; [exact Hgamma|]. split; [exact Hf|]. split; [exact Htimefinal|].
   intro i; specialize (Hcounts i).
   pose proof (cfg_flow_delta_at_most_one dimension i).
   simpl length; rewrite cfg_inject_length_succ; lra.
Qed.
