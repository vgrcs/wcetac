(* SPDX-License-Identifier: BSD-3-Clause
   Retirement observations of the executable CFG update, independent of counts. *)
From Stdlib Require Import List Bool Arith Relation_Operators.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore ComparisonRound CfgRound CfgCollectingSound CfgRetirementProgress
 CfgLiveUniqueness CfgPipelineOrder CfgFreshness CfgSequentialCursor CfgResourceSeparation
 CfgFetchAddresses CfgOldestProgress AssemblyMemoryCFG MemoryPipelineRound
 MemoryPipelineCollectingSound MemoryPipelineOldest MemoryPipelineOperands MemoryPipelineOrder
 MemoryPipelineSequential MemoryPipelineFetch MemoryPipelineRoundProgress Invariant.
Import ListNotations.

Lemma memory_assemble_records_retirement program model state core next retiring retired selected published prepared :
 memory_pipeline_assemble program model state core next retiring (Some retired) selected=RoundCoreSuccess (published,prepared) ->
 In (machine_round_retired_event retired) (machine_round_prepared_events prepared).
Proof.
 unfold memory_pipeline_assemble.
 destruct (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>memory_pipeline_issue program model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end) as [issue|reason]; try discriminate.
 destruct (memory_pipeline_slot program model (fst state) core retiring (Some retired) 0 (round_core_slot0 (round_core_slots core))); try discriminate.
 destruct (memory_pipeline_slot program model (fst state) core retiring (Some retired) 1 (round_core_slot1 (round_core_slots core))); try discriminate.
 destruct (memory_pipeline_slot program model (fst state) core retiring (Some retired) 2 (round_core_slot2 (round_core_slots core))); try discriminate.
 intro H; inversion H; subst prepared published.
 rewrite (proj1 (cfg_control_finish_keeps_observations _ _ _ _)).
 cbn [machine_round_publish_preparation machine_round_prepared_events].
 apply in_app_iff; right; left; reflexivity.
Qed.
Theorem memory_mem_update_records_retirement program parameters state core published prepared index task :
 cfg_live_unique core -> cfg_phase_serial_unique RoundMEM core ->
 (forall key,(key<15)%nat -> round_core_registers core key=loop_registers (order_core (fst state)) key) ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 memory_pipeline_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 memory_cfg_next program state=Some published /\
 In (RoundRetireObservation (round_core_task_occurrence task) (order_pc (fst published)) (round_core_task_cache task))
 (machine_round_prepared_events prepared).
Proof.
 intros Hunique Hphase Hcoherent Hslot Hmem Hstep.
 pose proof (cfg_mem_selector_covers core Hunique Hphase index task Hslot Hmem) as Hchosen.
 assert (Hfind:machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0=Some index).
 { destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [chosen|] eqn:Hfind; [|discriminate].
   unfold machine_round_chosen in Hchosen; apply Nat.eqb_eq in Hchosen; subst chosen; reflexivity. }
 unfold memory_pipeline_prepare in Hstep.
 destruct (match cfg_selected_control (memory_pipeline_order_image program) (fst state) core with
 | None=>true | Some selected=>match nth_error (machine_round_slot_list (round_core_slots core)) selected with
   | Some (RoundActive other)=>MachineComparisonCommit.comparison_retirement_oldest other (round_core_slots core) | _=>false end end); try discriminate.
 rewrite Hfind in Hstep.
 destruct (memory_pipeline_retirement program (comparison_round_model (memory_pipeline_order_image program) parameters) state core index) as [[next retired]|] eqn:Hretire; try discriminate.
 pose proof (@memory_pipeline_assemble_architecture _ _ _ _ _ _ _ _ _ _ Hstep) as Hpublished; subst published.
 pose proof (@memory_retirement_fields _ _ _ _ _ _ _ _ Hcoherent Hslot Hretire) as [_ [Hevent _]].
 split; [eapply memory_pipeline_retirement_architectural; exact Hretire|].
 setoid_rewrite <-Hevent; eapply memory_assemble_records_retirement; exact Hstep.
Qed.

Theorem memory_checked_oldest_eventually_observed p parameters model file entry zero signed unsigned memory evidence state core index task :
 memory_supported_source_image p ->
 check_invariant (memory_cfg_ops p) tt evidence=true ->
 memory_cfg_gamma (memory_cfg_entry p) (OrderState (LoopState entry file zero) signed unsigned,memory) ->
 clos_refl_trans _ (memory_successful_step p parameters)
 ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry) (state,core) ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)=true ->
 exists finish next prepared cache,
 clos_refl_trans _ (memory_successful_step p parameters) (state,core) finish /\
 memory_pipeline_prepare p parameters (fst finish) (snd finish)=RoundCoreSuccess (next,prepared) /\
 memory_cfg_next p (fst finish)=Some next /\
 In (RoundRetireObservation (round_core_task_occurrence task) (order_pc (fst next)) cache)
 (machine_round_prepared_events prepared).
Proof.
 intros Himage Hcheck Hinitial Hrun Hslot Hold.
 destruct (memory_checked_oldest_eventually_mem _ _ _ _ _ _ _ _ _ _ _ _ _ _ Himage Hcheck Hinitial Hrun Hslot Hold)
 as [[finalState finalCore] [final [Hpath [Hfinal [Hidentity Hmem]]]]].
 assert (HfinalRun:clos_refl_trans _ (memory_successful_step p parameters)
 ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry) (finalState,finalCore)).
 { eapply rt_trans; [exact Hrun|exact Hpath]. }
 destruct (memory_checked_prefix_value_coverage p parameters evidence
 ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry)
 (finalState,finalCore) Hcheck Hinitial HfinalRun) as [a [outputs [Ha [Hg Ho]]]].
 destruct (memory_initialized_update_progress _ _ _ _ _ _ _ _ _ _ _ _ Himage HfinalRun Ha Hg Ho) as [next [prepared Hstep]].
 pose proof (memory_cursor_invariant_prefix _ _ _ _ HfinalRun (memory_cursor_invariant_initial _ _ _ _ _ eq_refl)) as [_ [Hunique _]].
 pose proof (memory_prefix_pipeline_order _ _ _ _ HfinalRun (cfg_initial_pipeline_order _ _ _)) as [_ [_ [_ Hphase]]].
 pose proof (memory_prefix_operand_invariant _ _ _ _ HfinalRun (memory_initial_operand_invariant _ _ _ _ _ _ _ _)) as Hoperands.
 assert (Hcoherent:forall key,(key<15)%nat -> round_core_registers finalCore key=loop_registers (order_core (fst finalState)) key).
 { exact (proj1 Hoperands). }
 destruct (memory_mem_update_records_retirement _ _ _ _ _ _ _ _ Hunique Hphase Hcoherent Hfinal Hmem Hstep) as [Harchitecture Hevent].
 exists (finalState,finalCore),next,prepared,(round_core_task_cache final).
 rewrite Hidentity in Hevent; repeat split; assumption.
Qed.

From WcetProof Require Import CollectingTimedRound LocalRoundTiming MemoryPipelineTiming MemoryPipelineService.
(* Completion uses the independently declared service guarantee. No bound on
   traversal counts, per-instruction constant, or producer schedule is assumed. *)
Theorem memory_checked_oldest_timed_retirement p parameters model file entry zero signed unsigned memory evidence
 delay start departure labels events state core clock index task :
 memory_supported_source_image p ->
 check_invariant (memory_cfg_ops p) tt evidence=true ->
 memory_cfg_gamma (memory_cfg_entry p) (OrderState (LoopState entry file zero) signed unsigned,memory) ->
 local_pending_service
 (memory_emitted_pending p parameters delay
 ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry) start)
 departure delay ->
 memory_completed_trace p parameters delay
 ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry)
 start labels events (state,core) clock ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)=true ->
 exists moreLabels moreEvents after finish pc cache,
 memory_completed_trace p parameters delay (state,core) clock moreLabels moreEvents after finish /\
 In (RoundRetireObservation (round_core_task_occurrence task) pc cache) moreEvents.
Proof.
 intros Himage Hcheck Hinitial Hservice Htrace Hslot Hold.
 pose proof (memory_completed_trace_erases _ _ _ _ _ _ _ _ _ Htrace) as Hrun.
 destruct (memory_checked_oldest_eventually_observed _ _ _ _ _ _ _ _ _ _ _ _ _ _
 Himage Hcheck Hinitial Hrun Hslot Hold) as [middle [next [prepared [cache [Hpath [Hprepare [Harchitecture Hevent]]]]]]].
 destruct (memory_pipeline_prepared_path_realize _ _ _ _ _ _ _ _ Hservice Hpath _ _ _ Htrace)
 as [pathLabels [pathEvents [middleClock Htimed]]].
 pose proof (memory_completed_trace_append _ _ _ _ _ _ _ _ _ _ _ _ _ Htrace Htimed) as Hprefix.
 destruct middle as [middleState middleCore].
 destruct (memory_reachable_update_completes _ _ _ _ _ _ _ _ _ _ _ _ _ Hservice Hprefix Hprepare)
 as [finish Hupdate].
 exists (pathLabels++[machine_local_prepared_label prepared]),
 (pathEvents++machine_round_prepared_events prepared),
 (next,machine_round_prepared_after prepared),finish,(order_pc(fst next)),cache.
 split.
 - eapply memory_completed_trace_append; [exact Htimed|].
   rewrite <- (app_nil_r (machine_round_prepared_events prepared)).
   econstructor; [exact Hupdate|constructor].
 - apply in_app_iff; right; exact Hevent.
Qed.
