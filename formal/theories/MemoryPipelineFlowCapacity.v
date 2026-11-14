(* SPDX-License-Identifier: BSD-3-Clause
   Conservative capacities for actual CFG flow traversals, derived from the
   separate source-count/progress checker and round-progress theorem. *)
From Stdlib Require Import List Bool Arith ZArith QArith Lia Lqa Relation_Operators.
From WcetProof Require Import Invariant Flow FlowArray LocalRoundTiming AssemblyValueSemantics
 AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderTermination MachineRoundCore
 CfgRound CfgFreshness CfgLocalTiming CfgLocalClosure CfgCheckedInvariant
 CfgTimingCoverage CfgTimingPaths CfgFlowBinding CfgRoundCapacity CfgFlowCapacity
 AssemblyMemoryCFG AssemblyMemoryProgress MemoryPipelineRound MemoryPipelineOperands MemoryPipelineClosure
 MemoryPipelineInvariant MemoryPipelineTiming MemoryPipelineTimingCoverage MemoryPipelineTimingPaths
 MemoryPipelineFlowBinding MemoryPipelineRoundCounting.
Import ListNotations.
Local Open Scope Q_scope.
Theorem memory_bounded_timing_path_flow p evidence delay g project dimensions_at source labels target :
 memory_flow_binding_ok p evidence delay g project dimensions_at=true ->
 memory_timing_path p evidence source labels target ->
 forall counts charge,flow_prefix g (project source) counts charge ->
 exists finalCounts finalCharge,flow_prefix g (project target) finalCounts finalCharge /\
 charge+local_round_charge_sum delay labels<=finalCharge /\
 forall i,finalCounts i<=counts i+inject_Z (Z.of_nat (length labels)).
Proof.
 intros Hcheck Hpath; induction Hpath; intros counts charge Hprefix.
 - exists counts,charge; split; [exact Hprefix|]. split; [simpl; lra|intro i; change (counts i<=counts i+0); lra].
 - destruct (memory_timing_edge_flow p evidence delay g project dimensions_at source middle label Hcheck H)
 as [dimension [Hdim [Hs [Ht Hcost]]]].
 assert (Hnext:flow_prefix g (project middle) (fun j=>counts j+flow_delta dimension j)
 (charge+inject_Z (flow_cost (flow_edge_at g dimension)))).
 { rewrite <-Ht; apply FlowStep; [exact Hdim|rewrite Hs; exact Hprefix]. }
 destruct (IHHpath _ _ Hnext) as [finalCounts [finalCharge [Hfinal [Hcharge Hcounts]]]].
 exists finalCounts,finalCharge; split; [exact Hfinal|]. split; [simpl; lra|].
 intro i; specialize (Hcounts i). pose proof (cfg_flow_delta_at_most_one dimension i).
 simpl length; rewrite cfg_inject_length_succ; lra.
Qed.

Theorem memory_terminal_execution_bounded_flow p evidence delay g project dimensions_at
 before clock labels events after finish :
 memory_local_check p evidence=true -> memory_flow_binding_ok p evidence delay g project dimensions_at=true ->
 memory_normalized_gamma (memory_local_entry p) before ->
 memory_running_trace (memory_local_program p) (memory_local_model p) delay before clock labels events after finish ->
 memory_concrete_terminal p after=true ->
 exists counts charge, flow_prefix g (flow_exit g) counts charge /\ finish-clock<=charge /\
 forall i,counts i<=inject_Z (Z.of_nat (length labels)).
Proof.
 intros Hcheck Hbinding Hgamma Htrace Hterminal.
 assert (Hinitial:=Hcheck); unfold memory_local_check,check_invariant in Hinitial.
 destruct (bounded_annotation evidence (entry_reference evidence)) as [entry|] eqn:He; [|discriminate].
 apply andb_true_iff in Hinitial as [Hinclude _].
 assert (Hg:memory_normalized_gamma entry before) by (eapply memory_normalized_inclusion; [exact Hinclude|exact Hgamma]).
 destruct (memory_checked_trace_timing_path p evidence (entry_reference evidence) entry delay before clock labels events after finish
 Hcheck He Hg Htrace) as [target [upper [Hpath [Hu Hafter]]]].
 assert (Hentry:project (entry_reference evidence)=flow_entry g).
 { unfold memory_flow_binding_ok in Hbinding; apply andb_true_iff in Hbinding as [Hentry _]. now apply Nat.eqb_eq in Hentry. }
 assert (Hprefix:flow_prefix g (project (entry_reference evidence)) (fun _=>0) 0) by (rewrite Hentry; constructor).
 destruct (memory_bounded_timing_path_flow p evidence delay g project dimensions_at _ _ _ Hbinding Hpath _ _ Hprefix)
 as [counts [charge [Hflow [Hcharge Hcounts]]]].
 pose proof (memory_flow_terminal_binding p evidence delay g project dimensions_at target upper after Hbinding Hu Hafter Hterminal) as Hexit.
 pose proof (@memory_completed_trace_charge _ _ _ _ _ _ _ _ _ (memory_running_trace_completed _ _ _ _ _ _ _ _ _ Htrace)) as Helapsed.
 exists counts,charge; split; [now rewrite <-Hexit|]. split; [lra|intro i; specialize (Hcounts i); lra].
Qed.

Theorem memory_checked_terminal_flow_bound_using
 (lp_check:flow_graph->flow_witness->bool)
 (lp_sound:forall g w counts charge,lp_check g w=true ->
 flow_prefix g (flow_exit g) counts charge ->
 (forall i,(i<flow_size g)%nat -> counts i<=inject_Z (flow_capacity (flow_edge_at g i))) ->
 charge<=flow_claimed w)
 p evidence delay g witness project dimensions_at
 model file entry zero signed unsigned memory valueEvidence sites terms offsets upper ranks cap
 before clock labels events after finish :
 memory_local_check p evidence=true -> memory_flow_binding_ok p evidence delay g project dimensions_at=true ->
 memory_total_check (memory_local_program p) valueEvidence sites terms offsets upper ranks cap=true ->
 cfg_flow_capacities_ok g upper cap=true -> lp_check g witness=true ->
 memory_cfg_gamma (memory_cfg_entry (memory_local_program p)) (fst before) -> memory_normalized_gamma (memory_local_entry p) before ->
 clos_refl_trans _ (memory_successful_step (memory_local_program p) (memory_local_model p))
 ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry) before ->
 memory_running_trace (memory_local_program p) (memory_local_model p) delay before clock labels events after finish ->
 memory_concrete_terminal p after=true -> finish-clock<=flow_claimed witness.
Proof.
 intros Hinv Hbinding Hcount Hcaps Hlp Hv Hg Hrun Htrace Hterminal.
 pose proof (memory_checked_round_capacity (memory_local_program p) (memory_local_model p) model file entry zero signed unsigned memory delay
 valueEvidence sites terms offsets upper ranks cap before clock labels events after finish
 Hcount Hv Hrun Htrace) as Hrounds.
 destruct (memory_terminal_execution_bounded_flow p evidence delay g project dimensions_at before clock labels events after finish
 Hinv Hbinding Hg Htrace Hterminal) as [counts [charge [Hflow [Hcharge Hcounts]]]].
 assert (Hcapacity:forall i,(i<flow_size g)%nat -> counts i<=inject_Z (flow_capacity (flow_edge_at g i))).
 { intros i Hi. eapply Qle_trans; [apply Hcounts|]. rewrite <-Zle_Qle.
   pose proof (cfg_flow_capacity_checked g upper cap i Hcaps Hi). lia. }
 pose proof (lp_sound g witness counts charge Hlp Hflow Hcapacity); lra.
Qed.

(* The same execution-to-flow proof serves either exact LP implementation. *)
Definition memory_checked_terminal_flow_bound :=
 memory_checked_terminal_flow_bound_using check_flow checked_flow_bounds_completed_path.
Definition memory_checked_terminal_flow_bound_indexed :=
 memory_checked_terminal_flow_bound_using check_flow_indexed checked_flow_indexed_bounds_completed_path.
