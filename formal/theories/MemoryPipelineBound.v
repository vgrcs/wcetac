(* SPDX-License-Identifier: BSD-3-Clause
   Arbitrary supplied memory CFG evidence: immutable closure, independent
   counts/progress, checked timing projection and exact LP witness. *)
From Stdlib Require Import List Bool ZArith QArith Relation_Operators.
From WcetProof Require Import RegisterIdentity Invariant Flow FlowArray AssemblyValueSemantics
 FlowCheckWork MemoryCountLookup AssemblyOrderSemantics AssemblyMemoryCFG AssemblyMemoryPotential AssemblyMemoryProgress
 MachineRoundCore MachineProgram CfgExitCorrespondence CfgEmptyProgress CfgFlowCapacity
 MemoryPipelineRound MemoryPipelineOperands MemoryPipelineClosure MemoryPipelineInvariant
 MemoryPipelineTiming MemoryPipelineService MemoryPipelineFetch MemoryPipelineMaximal
 MemoryPipelineRoundCounting MemoryPipelineFlowBinding MemoryPipelineFlowCapacity LocalRoundTiming.
Local Open Scope Q_scope.
Definition memory_bound_components_check p evidence delay g witness project dimensions_at
 valueEvidence sites terms offsets upper ranks cap :=
 Z.eqb (memory_local_exit p) (memory_cfg_exit (memory_local_program p)) &&
 memory_local_check p evidence && memory_flow_binding_ok p evidence delay g project dimensions_at &&
 memory_lookup_total_check (memory_local_program p) valueEvidence sites terms offsets upper ranks cap &&
 cfg_flow_capacities_ok g upper cap && flow_complete_check g witness.
Lemma memory_bound_components_checked p evidence delay g witness project dimensions_at
 valueEvidence sites terms offsets upper ranks cap :
 memory_bound_components_check p evidence delay g witness project dimensions_at valueEvidence sites terms offsets upper ranks cap=true ->
 memory_local_exit p=memory_cfg_exit (memory_local_program p) /\
 memory_local_check p evidence=true /\ memory_flow_binding_ok p evidence delay g project dimensions_at=true /\
 memory_total_check (memory_local_program p) valueEvidence sites terms offsets upper ranks cap=true /\
 cfg_flow_capacities_ok g upper cap=true /\ check_flow_indexed g witness=true.
Proof.
 unfold memory_bound_components_check; rewrite memory_lookup_total_reference,flow_complete_check_refines,!andb_true_iff.
 intros [[[[[He Hi] Hb] Hcount] Hcap] Hlp]; apply Z.eqb_eq in He; tauto.
Qed.
Lemma memory_finished_is_concrete_terminal p state :
 memory_local_exit p=memory_cfg_exit (memory_local_program p) ->
 memory_finished_at (memory_local_program p) state -> memory_concrete_terminal p state=true.
Proof.
 destruct state as [architecture core]. intros He [Hnone [Hexit [Hdrained Hcursor]]].
 unfold memory_concrete_terminal; simpl in *; rewrite He,Hexit,Z.eqb_refl.
 assert (Hempty:machine_program_empty core=true).
 { destruct (cfg_drained_slots core Hdrained) as [a [b [c Hslots]]].
   unfold machine_program_empty; rewrite Hslots; reflexivity. }
 rewrite Hempty. unfold memory_local_exit_missing; rewrite He,<-Hexit,Hnone; reflexivity.
Qed.

Theorem memory_checked_finite_maximal_bound p evidence delay g witness project dimensions_at
 file entry zero signed unsigned memory start departure valueEvidence sites terms offsets upper ranks cap
 labels events after finish :
 let beginning := ((OrderState (LoopState entry file zero) signed unsigned,memory),
 machine_round_initial (memory_local_model p) file entry) in
 memory_bound_components_check p evidence delay g witness project dimensions_at valueEvidence sites terms offsets upper ranks cap=true ->
 memory_supported_source_image (memory_local_program p) ->
 local_pending_service (memory_emitted_pending (memory_local_program p) (memory_local_model p) delay beginning start) departure delay ->
 memory_cfg_gamma (memory_cfg_entry (memory_local_program p)) (fst beginning) ->
 memory_normalized_gamma (memory_local_entry p) beginning ->
 memory_running_trace (memory_local_program p) (memory_local_model p) delay beginning start labels events after finish ->
 memory_finite_maximal (memory_local_program p) (memory_local_model p) delay after finish ->
 memory_finished_at (memory_local_program p) after /\ finish-start<=flow_claimed witness.
Proof.
 cbn zeta; intros Hcheck Hsupported Hservice Hv Hg Htrace Hmaximal.
 destruct (memory_bound_components_checked _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcheck)
 as [He [Hi [Hb [Hcount [Hcaps Hlp]]]]].
 assert (Hvalue:check_invariant (memory_cfg_ops (memory_local_program p)) tt valueEvidence=true).
 { unfold memory_total_check,memory_potential_check in Hcount; rewrite !andb_true_iff in Hcount; tauto. }
 pose proof (memory_initialized_finite_maximal_is_exit (memory_local_program p) (memory_local_model p) (memory_local_model p)
 file entry zero signed unsigned memory delay start departure Hsupported Hservice valueEvidence labels events after finish
 Hvalue Hv (memory_running_trace_completed _ _ _ _ _ _ _ _ _ Htrace) Hmaximal) as Hfinished.
 split; [exact Hfinished|].
 eapply (memory_checked_terminal_flow_bound_indexed p evidence delay g witness project dimensions_at
 (memory_local_model p) file entry zero signed unsigned memory valueEvidence sites terms offsets upper ranks cap);
 try eassumption; [apply rt_refl|apply memory_finished_is_concrete_terminal; assumption].
Qed.

Theorem memory_checked_no_infinite_execution p evidence delay g witness project dimensions_at
 file entry zero signed unsigned memory states clocks labels events valueEvidence sites terms offsets upper ranks cap :
 memory_bound_components_check p evidence delay g witness project dimensions_at valueEvidence sites terms offsets upper ranks cap=true ->
 states 0%nat=((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial (memory_local_model p) file entry) ->
 memory_cfg_gamma (memory_cfg_entry (memory_local_program p)) (fst (states 0%nat)) ->
 ~(forall n,memory_running_update (memory_local_program p) (memory_local_model p) delay
 (states n) (clocks n) (labels n) (events n) (states (S n)) (clocks (S n))).
Proof.
 intros Hcheck Hinitial Hvalue Hrun.
 destruct (memory_bound_components_checked _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcheck) as [_ [_ [_ [Hcount _]]]].
 eapply memory_checked_no_infinite_running_trace; eassumption.
Qed.
