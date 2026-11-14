(* SPDX-License-Identifier: BSD-3-Clause
   Retirement observations of the executable CFG update, independent of counts. *)
From Stdlib Require Import List Bool Arith Relation_Operators.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore ComparisonRound CfgRound CfgCollectingSound CfgRetirementProgress
 CfgLiveUniqueness CfgPipelineOrder CfgFreshness CfgSequentialCursor CfgResourceSeparation
 CfgFetchAddresses CfgOldestProgress.
Import ListNotations.

Lemma cfg_assemble_records_retirement program model state core next retiring retired selected published prepared :
 cfg_assemble program model state core next retiring (Some retired) selected=RoundCoreSuccess (published,prepared) ->
 In (machine_round_retired_event retired) (machine_round_prepared_events prepared).
Proof.
 unfold cfg_assemble.
 destruct (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>comparison_round_issue program model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end) as [issue|reason]; try discriminate.
 destruct (cfg_slot program model state core retiring (Some retired) 0 (round_core_slot0 (round_core_slots core))); try discriminate.
 destruct (cfg_slot program model state core retiring (Some retired) 1 (round_core_slot1 (round_core_slots core))); try discriminate.
 destruct (cfg_slot program model state core retiring (Some retired) 2 (round_core_slot2 (round_core_slots core))); try discriminate.
 intro H; inversion H; subst prepared published.
 rewrite (proj1 (cfg_control_finish_keeps_observations _ _ _ _)).
 cbn [machine_round_publish_preparation machine_round_prepared_events].
 apply in_app_iff; right; left; reflexivity.
Qed.
Theorem cfg_mem_update_records_retirement program parameters state core published prepared index task :
 cfg_live_unique core -> cfg_phase_serial_unique RoundMEM core ->
 (forall key,(key<15)%nat -> round_core_registers core key=loop_registers (order_core state) key) ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 order_step program state published /\
 In (RoundRetireObservation (round_core_task_occurrence task) (order_pc published) (round_core_task_cache task))
 (machine_round_prepared_events prepared).
Proof.
 intros Hunique Hphase Hcoherent Hslot Hmem Hstep.
 pose proof (cfg_mem_selector_covers core Hunique Hphase index task Hslot Hmem) as Hchosen.
 assert (Hfind:machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0=Some index).
 { destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [chosen|] eqn:Hfind; [|discriminate].
   unfold machine_round_chosen in Hchosen; apply Nat.eqb_eq in Hchosen; subst chosen; reflexivity. }
 unfold cfg_prepare in Hstep.
 destruct (match cfg_selected_control program state core with
 | None=>true | Some selected=>match nth_error (machine_round_slot_list (round_core_slots core)) selected with
   | Some (RoundActive other)=>MachineComparisonCommit.comparison_retirement_oldest other (round_core_slots core) | _=>false end end); try discriminate.
 rewrite Hfind in Hstep.
 destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[next retired]|] eqn:Hretire; try discriminate.
 pose proof (@cfg_assemble_architecture _ _ _ _ _ _ _ _ _ _ Hstep) as Hpublished; subst published.
 pose proof (@cfg_retirement_fields _ _ _ _ _ _ _ _ Hcoherent Hslot Hretire) as [_ [Hevent _]].
 split; [eapply cfg_retirement_architectural; exact Hretire|].
 rewrite <-Hevent; eapply cfg_assemble_records_retirement; exact Hstep.
Qed.

Theorem cfg_initialized_oldest_eventually_observed program parameters model file entry zero signed unsigned state core index task :
 cfg_supported_source_image program ->
 clos_refl_trans _ (cfg_successful_step program parameters)
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) (state,core) ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)=true ->
 exists finish next prepared cache,
 clos_refl_trans _ (cfg_successful_step program parameters) (state,core) finish /\
 cfg_prepare program parameters (fst finish) (snd finish)=RoundCoreSuccess (next,prepared) /\
 order_step program (fst finish) next /\
 In (RoundRetireObservation (round_core_task_occurrence task) (order_pc next) cache)
 (machine_round_prepared_events prepared).
Proof.
 intros Himage Hrun Hslot Hold.
 destruct (cfg_initialized_oldest_eventually_mem _ _ _ _ _ _ _ _ _ _ _ _ Himage Hrun Hslot Hold) as [[finalState finalCore] [final [Hpath [Hfinal [Hidentity Hmem]]]]].
 assert (HfinalRun:clos_refl_trans _ (cfg_successful_step program parameters)
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) (finalState,finalCore)).
 { eapply rt_trans; [exact Hrun|exact Hpath]. }
 destruct (cfg_initialized_update_progress _ _ _ _ _ _ _ _ _ Himage HfinalRun) as [next [prepared Hstep]].
 pose proof (cfg_cursor_invariant_prefix _ _ _ _ HfinalRun (cfg_cursor_invariant_initial _ _ _ _ _ eq_refl)) as [_ [Hunique _]].
 pose proof (cfg_prefix_pipeline_order _ _ _ _ HfinalRun (cfg_initial_pipeline_order _ _ _)) as [_ [_ [_ Hphase]]].
 pose proof (cfg_prefix_base_operand_invariant _ _ _ _ HfinalRun (cfg_initialized_base_operand_invariant _ _ _ _ _ _ _)) as [Hcoherent _].
 destruct (cfg_mem_update_records_retirement _ _ _ _ _ _ _ _ Hunique Hphase Hcoherent Hfinal Hmem Hstep) as [Harchitecture Hevent].
 exists (finalState,finalCore),next,prepared,(round_core_task_cache final).
 rewrite Hidentity in Hevent; repeat split; assumption.
Qed.
