(* SPDX-License-Identifier: BSD-3-Clause
   Terminal source executions have drained the unchanged mixed pipeline.
   Draining is a derived exit property, never an admission requirement. *)
From Stdlib Require Import List Bool ZArith QArith Sorting.Permutation.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 AssemblyMemoryCFG Invariant MachineRoundCore CfgMachineCursor CfgCursorPath
 CfgExitCorrespondence BranchFlagDependencies MemoryPipelineRound MemoryPipelineProgress
 MemoryPipelineAdmission MemoryPipelineRoundProgress MemoryPipelineSequential
 MemoryPipelineTiming MemoryPipelineService MemoryPipelineFetch MemoryPipelineOldest LocalRoundTiming.
Import ListNotations.

Lemma memory_absent_source_has_no_pending_work p (state:memory_cfg_state) core :
 cfg_machine_cursor (memory_pipeline_order_image p) (fst state) core -> memory_sources p core ->
 memory_cfg_image p (order_pc (fst state))=None -> cfg_drained core.
Proof.
 intros [queue [Hperm [_ Hcursor]]] Hadmit Hnone.
 destruct queue as [|first rest].
 - unfold cfg_drained; apply Permutation_nil; apply Permutation_sym; exact Hperm.
 - exfalso.
   assert (Hin:In first (branch_pending_occurrences (round_core_slots core))).
   { eapply Permutation_in; [apply Permutation_sym; exact Hperm|left; reflexivity]. }
   unfold branch_pending_occurrences in Hin; apply in_flat_map in Hin.
   destruct Hin as [[reuse|task] [Hslot Hfirst]]; simpl in Hfirst; [contradiction|].
   destruct Hfirst as [Hfirst|[]].
   unfold memory_sources in Hadmit; rewrite Forall_forall in Hadmit.
   specialize (Hadmit _ Hslot); destruct Hadmit as [[instruction [Hsource _]] _].
   pose proof (cfg_cursor_head_address _ _ _ _ _ Hcursor) as Haddress.
   rewrite Hfirst,Haddress,Hnone in Hsource; discriminate.
Qed.

Definition memory_finite_maximal p parameters delay state clock :=
 ~exists label events after finish,memory_running_update p parameters delay state clock label events after finish.
Definition memory_finished_at p (state:memory_cfg_state * machine_round_core) :=
 memory_cfg_image p (order_pc (fst (fst state)))=None /\ order_pc (fst (fst state))=memory_cfg_exit p /\
 cfg_drained (snd state) /\ round_core_fetch_pc (snd state)=memory_cfg_exit p.

Section Initialized.
Variables (p:memory_cfg_problem) (parameters model:machine_round_model)
 (file:register_file Z) (entry:Z) (zero signed unsigned:bool) (memory:WordMemory.concrete_word_memory) (delay start:Q).
Let initial_machine := ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry).
Variable departure : nat -> Q -> Q -> Prop.
Hypothesis supported : memory_supported_source_image p.
Hypothesis service : local_pending_service
 (memory_emitted_pending p parameters delay initial_machine start) departure delay.

Theorem memory_initialized_finite_maximal_is_exit evidence labels events state clock :
 check_invariant (memory_cfg_ops p) tt evidence=true -> memory_cfg_gamma (memory_cfg_entry p) (fst initial_machine) ->
 memory_completed_trace p parameters delay initial_machine start labels events state clock ->
 memory_finite_maximal p parameters delay state clock -> memory_finished_at p state.
Proof.
 intros Hcheck Hvalue Htrace Hmaximal.
 pose proof (memory_completed_trace_erases _ _ _ _ _ _ _ _ _ Htrace) as Hrun.
 destruct (memory_checked_prefix_value_coverage _ _ _ initial_machine state Hcheck Hvalue Hrun)
 as [a [outputs [Ha [Hg Ho]]]].
 assert (Hnone:memory_cfg_image p (order_pc (fst (fst state)))=None).
 { destruct (memory_cfg_image p (order_pc (fst (fst state)))) eqn:Hsource; [|reflexivity].
   exfalso; apply Hmaximal; destruct state as [architecture core].
   eapply memory_initialized_nonterminal_successor; eauto. cbn in Hsource; congruence. }
 pose proof (memory_cursor_invariant_prefix _ _ _ _ Hrun (memory_cursor_invariant_initial _ _ _ _ _ eq_refl)) as [_ [_ Hcursor]].
 pose proof (memory_prefix_sources _ _ _ _ Hrun (memory_initial_sources _ _ _ _)) as Hsources.
 pose proof (memory_absent_source_has_no_pending_work _ _ _ Hcursor Hsources Hnone) as Hdrained.
 assert (Hexit:order_pc (fst (fst state))=memory_cfg_exit p).
 { destruct (memory_cfg_outputs_progress _ _ _ _ Ha Ho Hg) as [[_ Hexit]|[next Hnext]]; [exact Hexit|].
   unfold memory_cfg_next in Hnext; rewrite Hnone in Hnext; discriminate. }
 pose proof (cfg_drained_cursor_agrees _ _ _ Hcursor Hdrained) as Hagree.
 unfold memory_finished_at; repeat split; auto; congruence.
Qed.

Theorem memory_initialized_finite_maximal_charge evidence labels events state finish :
 check_invariant (memory_cfg_ops p) tt evidence=true -> memory_cfg_gamma (memory_cfg_entry p) (fst initial_machine) ->
 memory_completed_trace p parameters delay initial_machine start labels events state finish ->
 memory_finite_maximal p parameters delay state finish ->
 memory_finished_at p state /\ Qle (Qminus finish start) (local_round_charge_sum delay labels).
Proof.
 intros Hcheck Hvalue Htrace Hmaximal; split.
 - eapply memory_initialized_finite_maximal_is_exit; eauto.
 - eapply memory_completed_trace_charge; exact Htrace.
Qed.
End Initialized.

From WcetProof Require Import AssemblyMemoryPotential AssemblyMemoryProgress MemoryPipelineRoundCounting.
Theorem memory_checked_maximal_execution_accounting p parameters model file entry zero signed unsigned memory
 delay start departure evidence sites terms offsets upper ranks cap labels events after finish :
 let beginning := ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry) in
 memory_supported_source_image p ->
 memory_total_check p evidence sites terms offsets upper ranks cap=true ->
 memory_cfg_gamma (memory_cfg_entry p) (fst beginning) ->
 local_pending_service (memory_emitted_pending p parameters delay beginning start) departure delay ->
 memory_running_trace p parameters delay beginning start labels events after finish ->
 memory_finite_maximal p parameters delay after finish ->
 memory_finished_at p after /\
 Qle (Qminus finish start) (local_round_charge_sum delay labels) /\
 (length labels<=5*Z.to_nat((cap+1)*upper+cap)+4)%nat.
Proof.
 cbn zeta; intros Himage Htotal Hinitial Hservice Htrace Hmaximal.
 assert (Hvalue:check_invariant (memory_cfg_ops p) tt evidence=true).
 { unfold memory_total_check,memory_potential_check in Htotal; rewrite !andb_true_iff in Htotal; tauto. }
 destruct (memory_initialized_finite_maximal_charge p parameters model file entry zero signed unsigned memory
 delay start departure Himage Hservice evidence labels events after finish Hvalue Hinitial
 (memory_running_trace_completed _ _ _ _ _ _ _ _ _ Htrace) Hmaximal) as [Hexit Hcharge].
 split; [exact Hexit|]; split; [exact Hcharge|].
 eapply memory_checked_total_bounds_rounds; [exact Htotal|exact Hinitial|exact Htrace].
Qed.
