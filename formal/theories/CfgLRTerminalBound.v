(* SPDX-License-Identifier: BSD-3-Clause
   Finite terminal LR bounds from independently checked invariants, traversal
   evidence, graph binding and exact LP evidence. No optimizer/TU premise. *)
From Stdlib Require Import List Bool QArith ZArith Lia Lqa Relation_Operators.
From WcetProof Require Import Invariant Flow FlowArray MachineRoundCore
 AssemblyValueSemantics AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderTermination
 CfgFreshness CfgLocalClosure CfgCheckedInvariant CfgFlowBinding CfgFlowCapacity CfgRoundCapacity
 AssemblyMemoryCFG AssemblyMemoryProgress MemoryPipelineOperands MemoryPipelineClosure
 MemoryPipelineInvariant MemoryPipelineFlowBinding
 LRSemantics LRResidualTiming LRLabelCharges CfgLRFlow CfgLRCountProjection.
Import ListNotations.
Local Open Scope Q_scope.

Theorem cfg_lr_terminal_flow p evidence theta rho g project dimensions before labels observations after finish :
 0<=theta -> 0<rho ->
 cfg_local_check p evidence=true ->
 cfg_flow_binding_ok p evidence
 (lr_label_delay theta rho (round_core_model_request_size (cfg_local_model p))) g project dimensions=true ->
 cfg_normalized_gamma (cfg_local_entry p) before ->
 cfg_lr_observed_trace p theta rho before (lr_service_initial theta) labels observations after finish ->
 cfg_concrete_terminal p after=true ->
 exists counts charge,flow_prefix g (flow_exit g) counts charge /\
 lr_service_clock finish<=charge /\
 forall i,counts i<=inject_Z(Z.of_nat(length labels)).
Proof.
 intros Ht Hr Hcheck Hbinding Hg Htrace Hterminal.
 assert (Hinitial:=Hcheck); unfold cfg_local_check,check_invariant in Hinitial.
 destruct (bounded_annotation evidence (entry_reference evidence)) as [entry|] eqn:He; [|discriminate].
 apply andb_true_iff in Hinitial as [Hinclude _].
 assert (Hentrygamma:cfg_normalized_gamma entry before).
 { eapply cfg_normalized_inclusion; eauto. }
 assert (Hentry:project (entry_reference evidence)=flow_entry g).
 { unfold cfg_flow_binding_ok in Hbinding; apply andb_true_iff in Hbinding as [Hentry _].
   now apply Nat.eqb_eq in Hentry. }
 assert (Hprefix:flow_prefix g (project (entry_reference evidence)) (fun _=>0) 0).
 { rewrite Hentry; constructor. }
 destruct (cfg_lr_trace_flow _ _ _ _ _ _ _ _ _ _ _ _ _
 Ht Hr Hcheck Hbinding Htrace _ _ _ _ He Hentrygamma Hprefix (lr_residual_initial theta rho))
 as [target [upper [counts [charge [Hu [Hafter [Hflow [Htime Hcounts]]]]]]]].
 pose proof (cfg_flow_terminal_binding _ _ _ _ _ _ _ _ _ Hbinding Hu Hafter Hterminal) as Hexit.
 exists counts,charge; split; [now rewrite <-Hexit|].
 split; [exact (proj1 Htime)|].
 intro i; specialize (Hcounts i); lra.
Qed.
Theorem cfg_lr_terminal_bound_using
 (lp_check:flow_graph->flow_witness->bool)
 (lp_sound:forall g w counts charge,lp_check g w=true ->
 flow_prefix g (flow_exit g) counts charge ->
 (forall i,(i<flow_size g)%nat -> counts i<=inject_Z (flow_capacity (flow_edge_at g i))) ->
 charge<=flow_claimed w)
 p evidence theta rho g witness project dimensions_at
 model file entry zero signed unsigned initial rows sites terms offsets upper ranks cap
 before labels events after finish :
 0<=theta -> 0<rho ->
 cfg_local_check p evidence=true -> cfg_flow_binding_ok p evidence (lr_label_delay theta rho (round_core_model_request_size (cfg_local_model p))) g project dimensions_at=true ->
 order_total_check (cfg_local_program p) (cfg_local_exit p) initial rows sites terms offsets upper ranks cap=true ->
 cfg_flow_capacities_ok g upper cap=true -> lp_check g witness=true ->
 order_gamma initial (fst before) -> cfg_normalized_gamma (cfg_local_entry p) before ->
 clos_refl_trans _ (cfg_successful_step (cfg_local_program p) (cfg_local_model p))
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) before ->
 cfg_lr_observed_trace p theta rho before (lr_service_initial theta) labels events after finish ->
 cfg_concrete_terminal p after=true -> lr_service_clock finish<=flow_claimed witness.
Proof.
 intros Ht Hr Hinv Hbinding Hcount Hcaps Hlp Hv Hg Hrun Htrace Hterminal.
 assert (Hrounds:(length labels<=cfg_total_round_capacity upper cap)%nat).
 { eapply cfg_lr_checked_round_capacity; eauto. }
 destruct (cfg_lr_terminal_flow _ _ _ _ _ _ _ _ _ _ _ _
 Ht Hr Hinv Hbinding Hg Htrace Hterminal) as [counts [charge [Hflow [Hcharge Hcounts]]]].
 assert (Hcapacity:forall i,(i<flow_size g)%nat -> counts i<=inject_Z (flow_capacity (flow_edge_at g i))).
 { intros i Hi. eapply Qle_trans; [apply Hcounts|]. rewrite <-Zle_Qle.
   pose proof (cfg_flow_capacity_checked g upper cap i Hcaps Hi). lia. }
 pose proof (lp_sound g witness counts charge Hlp Hflow Hcapacity); lra.
Qed.
Definition cfg_lr_terminal_bound :=
 cfg_lr_terminal_bound_using check_flow checked_flow_bounds_completed_path.
Definition cfg_lr_terminal_bound_indexed :=
 cfg_lr_terminal_bound_using check_flow_indexed checked_flow_indexed_bounds_completed_path.

Theorem memory_lr_terminal_flow p evidence theta rho g project dimensions before labels observations after finish :
 0<=theta -> 0<rho ->
 memory_local_check p evidence=true ->
 memory_flow_binding_ok p evidence
 (lr_label_delay theta rho (round_core_model_request_size (memory_local_model p))) g project dimensions=true ->
 memory_normalized_gamma (memory_local_entry p) before ->
 memory_lr_observed_trace p theta rho before (lr_service_initial theta) labels observations after finish ->
 memory_concrete_terminal p after=true ->
 exists counts charge,flow_prefix g (flow_exit g) counts charge /\
 lr_service_clock finish<=charge /\
 forall i,counts i<=inject_Z(Z.of_nat(length labels)).
Proof.
 intros Ht Hr Hcheck Hbinding Hg Htrace Hterminal.
 assert (Hinitial:=Hcheck); unfold memory_local_check,check_invariant in Hinitial.
 destruct (bounded_annotation evidence (entry_reference evidence)) as [entry|] eqn:He; [|discriminate].
 apply andb_true_iff in Hinitial as [Hinclude _].
 assert (Hentrygamma:memory_normalized_gamma entry before).
 { eapply memory_normalized_inclusion; eauto. }
 assert (Hentry:project (entry_reference evidence)=flow_entry g).
 { unfold memory_flow_binding_ok in Hbinding; apply andb_true_iff in Hbinding as [Hentry _].
   now apply Nat.eqb_eq in Hentry. }
 assert (Hprefix:flow_prefix g (project (entry_reference evidence)) (fun _=>0) 0).
 { rewrite Hentry; constructor. }
 destruct (memory_lr_trace_flow _ _ _ _ _ _ _ _ _ _ _ _ _
 Ht Hr Hcheck Hbinding Htrace _ _ _ _ He Hentrygamma Hprefix (lr_residual_initial theta rho))
 as [target [upper [counts [charge [Hu [Hafter [Hflow [Htime Hcounts]]]]]]]].
 pose proof (memory_flow_terminal_binding _ _ _ _ _ _ _ _ _ Hbinding Hu Hafter Hterminal) as Hexit.
 exists counts,charge; split; [now rewrite <-Hexit|].
 split; [exact (proj1 Htime)|].
 intro i; specialize (Hcounts i); lra.
Qed.
Theorem memory_lr_terminal_bound_using
 (lp_check:flow_graph->flow_witness->bool)
 (lp_sound:forall g w counts charge,lp_check g w=true ->
 flow_prefix g (flow_exit g) counts charge ->
 (forall i,(i<flow_size g)%nat -> counts i<=inject_Z (flow_capacity (flow_edge_at g i))) ->
 charge<=flow_claimed w)
 p evidence theta rho g witness project dimensions_at
 model file entry zero signed unsigned memory valueEvidence sites terms offsets upper ranks cap
 before labels events after finish :
 0<=theta -> 0<rho ->
 memory_local_check p evidence=true -> memory_flow_binding_ok p evidence (lr_label_delay theta rho (round_core_model_request_size (memory_local_model p))) g project dimensions_at=true ->
 memory_total_check (memory_local_program p) valueEvidence sites terms offsets upper ranks cap=true ->
 cfg_flow_capacities_ok g upper cap=true -> lp_check g witness=true ->
 memory_cfg_gamma (memory_cfg_entry (memory_local_program p)) (fst before) -> memory_normalized_gamma (memory_local_entry p) before ->
 clos_refl_trans _ (memory_successful_step (memory_local_program p) (memory_local_model p))
 ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry) before ->
 memory_lr_observed_trace p theta rho before (lr_service_initial theta) labels events after finish ->
 memory_concrete_terminal p after=true -> lr_service_clock finish<=flow_claimed witness.
Proof.
 intros Ht Hr Hinv Hbinding Hcount Hcaps Hlp Hv Hg Hrun Htrace Hterminal.
 assert (Hrounds:(length labels<=cfg_total_round_capacity upper cap)%nat).
 { eapply memory_lr_checked_round_capacity; eauto. }
 destruct (memory_lr_terminal_flow _ _ _ _ _ _ _ _ _ _ _ _
 Ht Hr Hinv Hbinding Hg Htrace Hterminal) as [counts [charge [Hflow [Hcharge Hcounts]]]].
 assert (Hcapacity:forall i,(i<flow_size g)%nat -> counts i<=inject_Z (flow_capacity (flow_edge_at g i))).
 { intros i Hi. eapply Qle_trans; [apply Hcounts|]. rewrite <-Zle_Qle.
   pose proof (cfg_flow_capacity_checked g upper cap i Hcaps Hi). lia. }
 pose proof (lp_sound g witness counts charge Hlp Hflow Hcapacity); lra.
Qed.
Definition memory_lr_terminal_bound :=
 memory_lr_terminal_bound_using check_flow checked_flow_bounds_completed_path.
Definition memory_lr_terminal_bound_indexed :=
 memory_lr_terminal_bound_using check_flow_indexed checked_flow_indexed_bounds_completed_path.
