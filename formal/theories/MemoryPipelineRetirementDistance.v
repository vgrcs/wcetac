(* SPDX-License-Identifier: BSD-3-Clause
   Quantitative local progress of actual completed rounds. This is a phase
   argument, independent of loop counts and of instruction timing constants. *)
From Stdlib Require Import List Arith Lia Relation_Operators.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore MachineRoundOrdering MachineComparisonCommit
 CfgRound CfgLocalTiming CfgObservationAccounting CfgOldestProgress CfgRetirementEvents
 CfgTaskAdmission CfgResourceSeparation CfgFreshness CfgSequentialCursor CfgPipelineOrder CfgFetchAddresses CfgOperandProtection MemoryPipelineRetirementEvents MemoryPipelineOldest MemoryPipelineTiming
 MemoryPipelineProgress MemoryPipelineRound MemoryPipelineOperands MemoryPipelineAdmission MemoryPipelineOrder MemoryPipelineSequential MemoryPipelineRoundProgress.
Import ListNotations.
Local Open Scope nat_scope.

Theorem memory_oldest_retirement_free_distance program parameters model file entry zero signed unsigned memory delay
 before clock labels events after finish :
 memory_completed_trace program parameters delay before clock labels events after finish ->
 forall state core index task,
 before=(state,core) ->
 clos_refl_trans _ (memory_successful_step program parameters)
 ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry) (state,core) ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 comparison_retirement_oldest task (round_core_slots core)=true ->
 cfg_retirement_count events=0 ->
 length labels+machine_round_phase_rank (round_core_task_phase task)<=3.
Proof.
 intro Htrace; induction Htrace; intros state0 core index task E Hrun Hslot Hold Hfree; subst.
 - simpl. destruct (round_core_task_phase task); simpl; lia.
 - rewrite cfg_retirement_count_app in Hfree.
   assert (HfreeHead:cfg_retirement_count events=0) by lia.
   assert (HfreeTail:cfg_retirement_count rest=0) by lia.
   inversion H; subst.
   pose proof (memory_cursor_invariant_prefix _ _ _ _ Hrun (memory_cursor_invariant_initial _ _ _ _ _ eq_refl)) as [Hfresh [Hunique Hcursor]].
   pose proof (memory_prefix_pipeline_order _ _ _ _ Hrun (cfg_initial_pipeline_order _ _ _)) as [_ [Hordered [_ Hphase]]].
   pose proof (memory_prefix_sources _ _ _ _ Hrun (MemoryPipelineAdmission.memory_initial_sources _ _ _ _)) as Hsources.
   assert (Hadmit:memory_pipeline_task_admitted program task).
   { unfold memory_sources in Hsources; rewrite Forall_forall in Hsources.
     exact (Hsources _ (nth_error_In _ _ Hslot)). }
   destruct (round_core_task_phase task) eqn:Htaskphase.
   all: try (exfalso;
     pose proof (memory_prefix_operand_invariant _ _ _ _ Hrun (memory_initial_operand_invariant _ _ _ _ _ _ _ _)) as [Hcoherent _];
     match goal with Hprepare:memory_pipeline_prepare _ _ _ _=RoundCoreSuccess _ |- _ =>
       destruct (memory_mem_update_records_retirement _ _ _ _ _ _ _ _ Hunique Hphase Hcoherent Hslot Htaskphase Hprepare) as [_ Hevent]
     end;
     pose proof (cfg_observed_retirement_positive _ _ _ _ Hevent); lia).
   all: assert (Hnonmem:round_core_task_phase task<>RoundMEM) by (rewrite Htaskphase; discriminate).
   all: match goal with Hprepare:memory_pipeline_prepare _ _ _ _=RoundCoreSuccess _ |- _ =>
     destruct (memory_oldest_nonmem_prepare_advances _ _ _ _ _ _ _ _ Hunique Hordered Hadmit Hslot Hold Hnonmem Hprepare)
     as [advanced [Hadvanced [Hocc Hrank]]];
     assert (Hsingle:memory_successful_step program parameters (state0,core) (next,machine_round_prepared_after prepared))
       by (exists prepared; split; [exact Hprepare|reflexivity]);
     assert (Hnext:clos_refl_trans _ (memory_successful_step program parameters)
       ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry)
       (next,machine_round_prepared_after prepared)) by (eapply rt_trans; [exact Hrun|apply rt_step; exact Hsingle]);
     assert (HnextOldest:comparison_retirement_oldest advanced (round_core_slots (machine_round_prepared_after prepared))=true)
       by (eapply memory_surviving_oldest_stays_oldest; [exact Hfresh|eapply nth_error_In; exact Hslot|exact Hold|exact Hprepare|exact Hocc])
     end.
   all: specialize (IHHtrace _ _ _ _ eq_refl Hnext Hadvanced HnextOldest HfreeTail).
   all: rewrite Htaskphase in Hrank; simpl in Hrank; simpl; lia.
Qed.

From WcetProof Require Import CfgEmptyProgress CfgExitCorrespondence CfgMachineCursor BranchFlagDependencies AssemblyMemoryCFG.
Theorem memory_empty_successful_update_refills program parameters state core published prepared instruction :
 cfg_drained core -> memory_cfg_image program (round_core_fetch_pc core)=Some instruction ->
 memory_pipeline_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 ~cfg_drained (machine_round_prepared_after prepared).
Proof.
 intros Hempty Hsource Hstep.
 destruct (cfg_drained_slots _ Hempty) as [a [b [c Hslots]]].
 unfold memory_pipeline_prepare,cfg_selected_control in Hstep; rewrite Hslots in Hstep.
 cbn [machine_round_slot_list machine_round_find_slot cfg_mem] in Hstep.
 unfold memory_pipeline_assemble in Hstep; rewrite Hslots in Hstep.
 destruct a,b,c;
 cbn [machine_round_reuse_index machine_round_slot_list machine_round_find_slot machine_round_is_old_done] in Hstep;
 unfold memory_pipeline_issue in Hstep; rewrite Hsource in Hstep;
 destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))); try discriminate;
 destruct (memory_pipeline_supported instruction); try discriminate;
 unfold memory_pipeline_slot in Hstep; try rewrite Hslots in Hstep;
 cbn [round_core_slot0 round_core_slot1 round_core_slot2 machine_round_chosen] in Hstep;
 inversion Hstep; subst prepared published;
 unfold cfg_drained,branch_pending_occurrences;
 cbn [cfg_control_finish machine_round_publish_preparation machine_round_prepared_after
 machine_round_issue_occurrence machine_round_issue_slot machine_round_output_slot round_core_slots
 machine_round_chosen machine_round_slot_list]; discriminate.
Qed.

Theorem memory_nonterminal_retirement_free_distance program parameters model file entry zero signed unsigned memory delay
 state core clock labels events after finish instruction :
 clos_refl_trans _ (memory_successful_step program parameters)
 ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry) (state,core) ->
 memory_cfg_image program (order_pc (fst state))=Some instruction ->
 memory_completed_trace program parameters delay (state,core) clock labels events after finish ->
 cfg_retirement_count events=0 -> length labels<=4.
Proof.
 intros Hrun Hsource Htrace Hfree.
 pose proof (memory_cursor_invariant_prefix _ _ _ _ Hrun (memory_cursor_invariant_initial _ _ _ _ _ eq_refl)) as [_ [_ Hcursor]].
 destruct (branch_pending_occurrences (round_core_slots core)) as [|head rest] eqn:Hpending.
 - assert (Hdrained:cfg_drained core) by exact Hpending.
   pose proof (cfg_drained_cursor_agrees _ _ _ Hcursor Hdrained) as Hagree; cbn in Hagree.
   inversion Htrace; subst; [simpl; lia|].
   match goal with Hupdate:memory_completed_update _ _ _ _ _ _ _ _ _ |- _ => inversion Hupdate; subst end.
   match goal with Hprepare:memory_pipeline_prepare _ _ _ _=RoundCoreSuccess _ |- _ =>
   assert (Hlive:~cfg_drained (machine_round_prepared_after prepared))
     by (eapply memory_empty_successful_update_refills; [exact Hdrained|rewrite <-Hagree; exact Hsource|exact Hprepare]);
   assert (Hnext:clos_refl_trans _ (memory_successful_step program parameters)
    ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry)
    (next,machine_round_prepared_after prepared))
     by (eapply rt_trans; [exact Hrun|apply rt_step; exists prepared; split; [exact Hprepare|reflexivity]])
   end.
   pose proof (memory_cursor_invariant_prefix _ _ _ _ Hnext (memory_cursor_invariant_initial _ _ _ _ _ eq_refl)) as [_ [_ HnextCursor]].
   destruct (cfg_nonempty_cursor_has_oldest _ _ _ HnextCursor Hlive) as [index [task [Hslot Hold]]].
   rewrite cfg_retirement_count_app in Hfree.
   match goal with Htail:memory_completed_trace _ _ _ (next,_) _ _ _ _ _ |- _ =>
    pose proof (memory_oldest_retirement_free_distance program parameters model file entry zero signed unsigned memory delay
      _ _ _ _ _ _ Htail _ _ _ _ eq_refl Hnext Hslot Hold ltac:(lia)) as Hdistance
   end. simpl; lia.
 - assert (Hlive:~cfg_drained core) by (unfold cfg_drained; rewrite Hpending; discriminate).
   destruct (cfg_nonempty_cursor_has_oldest _ _ _ Hcursor Hlive) as [index [task [Hslot Hold]]].
   pose proof (memory_oldest_retirement_free_distance program parameters model file entry zero signed unsigned memory delay
    _ _ _ _ _ _ Htrace _ _ _ _ eq_refl Hrun Hslot Hold Hfree). lia.
Qed.
