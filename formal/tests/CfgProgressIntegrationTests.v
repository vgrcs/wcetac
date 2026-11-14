(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith Relation_Operators.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineRoundCoreTests
 AssemblyValueSemantics AssemblyOrderSemantics ComparisonRound CfgRound CfgFreshness
 CfgTaskAdmission CfgStageProgress CfgRetirementProgress CfgCountdownTests.
Import ListNotations.
Open Scope Z_scope.
Theorem cfg_countdown_prefix_keeps_supported_sources after :
 clos_refl_trans _ (cfg_successful_step countdown_program round_test_model)
 (countdown_state,countdown_core) after -> cfg_sources_admitted countdown_program (snd after).
Proof. intro H; eapply cfg_prefix_sources; [exact H|apply cfg_initial_sources]. Qed.
Theorem cfg_countdown_comparison_ready after index task :
 clos_refl_trans _ (cfg_successful_step countdown_program round_test_model)
 (countdown_state,countdown_core) after ->
 nth_error (machine_round_slot_list (round_core_slots (snd after))) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM -> occurrence_address (round_core_task_occurrence task)=4 ->
 exists next retired, cfg_retirement countdown_program (comparison_round_model countdown_program round_test_model)
 (fst after) (snd after) index=Some (next,retired).
Proof.
 intros Hrun Hslot Hphase Hpc.
 eapply (cfg_initialized_comparison_retirement_progress countdown_program round_test_model round_test_model countdown_file 0 false false false after index task (LoopCompareZero R0) R0 0); eauto.
 rewrite Hpc; reflexivity.
Qed.
Example cfg_stale_saved_pc_is_not_admitted :
 ~cfg_task_admitted countdown_program
 (MachineRoundTask (InstructionOccurrence 0 0) 99 RoundDI countdown_file [] (fun _=>None)).
Proof. intros [_ H]; discriminate. Qed.
Example cfg_missing_live_source_is_not_admitted :
 ~cfg_task_admitted countdown_program (round_test_task RoundDI 3 12 countdown_file []).
Proof. intros [[instruction [H _]] _]; discriminate. Qed.
Example cfg_alias_numeric_stage_has_successor :
 exists output, cfg_slot (fun pc=>if Z.eqb pc 0 then Some (OrderBase (LoopAdd SL FP 1)) else None)
 (comparison_round_model (fun pc=>if Z.eqb pc 0 then Some (OrderBase (LoopAdd SL FP 1)) else None) round_test_model)
 countdown_state countdown_core None None 0%nat
 (RoundActive (round_test_task RoundEX 0 0 countdown_file []))=RoundCoreSuccess output.
Proof. vm_compute; eexists; reflexivity. Qed.
Definition cfg_top_address_program pc := if Z.eqb pc 4294967288 then Some (OrderBase (LoopAdd R0 R0 1)) else None.
Definition cfg_top_address_state := OrderState (LoopState 4294967288 round_test_zero false) false false.
Definition cfg_top_address_initial := machine_round_initial round_test_model round_test_zero 4294967288.
Definition cfg_top_address_first := cfg_prepare cfg_top_address_program round_test_model cfg_top_address_state cfg_top_address_initial.
Example cfg_top_address_first_fetch_succeeds :
 exists next prepared, cfg_top_address_first=RoundCoreSuccess (next,prepared).
Proof. vm_compute; eexists; eexists; reflexivity. Qed.
Example cfg_end_of_image_allows_pending_work :
 exists next prepared, match cfg_top_address_first with
 | RoundCoreUnknown reason=>RoundCoreUnknown reason
 | RoundCoreSuccess (next,p)=>cfg_prepare cfg_top_address_program round_test_model next (machine_round_prepared_after p)
 end=RoundCoreSuccess (next,prepared).
Proof. vm_compute; eexists; eexists; reflexivity. Qed.
Example cfg_top_fallthrough_has_no_instruction : cfg_top_address_program 4294967292=None.
Proof. reflexivity. Qed.

(* The original counterexample now completes without a special exit rule or a
   narrower source address range. Fuel here bounds only the regression run. *)
Example cfg_top_address_retires_and_drains :
 countdown_observe (cfg_test_run cfg_top_address_program 4294967292 10
 cfg_top_address_state cfg_top_address_initial) =
 Some (4294967292,1,4294967292,1%nat,true).
Proof. vm_compute; reflexivity. Qed.

(* Looking up an actual instruction at an unsupported address still fails. *)
Example cfg_present_instruction_at_unsupported_pc_is_unknown :
 comparison_round_issue (fun _=>Some (OrderBase (LoopAdd R0 R0 1))) round_test_model
 (machine_round_initial round_test_model round_test_zero 4294967292) =
 RoundCoreUnknown RoundUnsupportedAddress.
Proof. vm_compute; reflexivity. Qed.

From WcetProof Require Import CollectingSlots CollectingRound CfgCollecting CfgCollectingTests.
Definition cfg_top_abstract_core := CollectingCore cfg_demo_registers 4294967292
 (collecting_core_slots cfg_demo_core) 1 0 (fun _=>None).
Example cfg_absent_abstract_fetch_preserves_idle_issue :
 acfg_issue cfg_top_address_program round_test_model cfg_top_abstract_core =
 RoundCoreSuccess [collecting_idle_issue cfg_top_abstract_core].
Proof. vm_compute; reflexivity. Qed.
Example cfg_present_abstract_instruction_at_unsupported_pc_is_unknown :
 acfg_issue (fun _=>Some (OrderBase (LoopAdd R0 R0 1))) round_test_model
 cfg_top_abstract_core = RoundCoreUnknown RoundUnsupportedAddress.
Proof. vm_compute; reflexivity. Qed.

Theorem cfg_countdown_numeric_retirement_ready after index task :
 clos_refl_trans _ (cfg_successful_step countdown_program round_test_model)
 (countdown_state,countdown_core) after ->
 nth_error (machine_round_slot_list (round_core_slots (snd after))) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM -> occurrence_address (round_core_task_occurrence task)=0 ->
 exists next retired, cfg_retirement countdown_program (comparison_round_model countdown_program round_test_model)
 (fst after) (snd after) index=Some (next,retired).
Proof.
 intros Hrun Hslot Hmem Hpc.
 eapply (cfg_initialized_numeric_retirement_progress countdown_program round_test_model round_test_model countdown_file 0 false false false after index task
 (LoopSub R0 R0 1) (MachineInstructions.MachineBinary MachineInstructions.MachineSub R0 R0 (MachineInstructions.MachineConstant 1))); eauto.
 rewrite Hpc; reflexivity.
Qed.

Definition cfg_wrapping_add_program pc := if Z.eqb pc 0 then
 Some (OrderBase (LoopAdd SL FP 4294967297)) else None.
Definition cfg_wrapping_file := register_write round_test_zero FP 2147483647.
Example cfg_wrapping_alias_add_retires :
 match cfg_test_run cfg_wrapping_add_program 4 10
 (OrderState (LoopState 0 cfg_wrapping_file false) false false)
 (machine_round_initial round_test_model cfg_wrapping_file 0) with
 | RoundCoreSuccess (state,core)=>Some (register_read (loop_registers (order_core state)) R10,countdown_idle core)
 | _=>None end=Some (-2147483648,true).
Proof. vm_compute; reflexivity. Qed.
Definition cfg_wrapping_sub_program pc := if Z.eqb pc 0 then
 Some (OrderBase (LoopSub SL FP (-4294967297))) else None.
Example cfg_wrapping_negative_immediate_sub_retires :
 match cfg_test_run cfg_wrapping_sub_program 4 10
 (OrderState (LoopState 0 cfg_wrapping_file false) false false)
 (machine_round_initial round_test_model cfg_wrapping_file 0) with
 | RoundCoreSuccess (state,core)=>Some (register_read (loop_registers (order_core state)) R10,countdown_idle core)
 | _=>None end=Some (-2147483648,true).
Proof. vm_compute; reflexivity. Qed.

From Stdlib Require Import Sorting.Permutation Sorting.Sorted.
From WcetProof Require Import CfgMachineCursor CfgCursorPath.
Definition cfg_duplicate_branch_program pc := if Z.eqb pc 0 then Some (OrderBranch SignedGT 0) else None.
Definition cfg_duplicate_branch_state := OrderState (LoopState 0 round_test_zero false) false false.
Definition cfg_duplicate_branch_core := round_test_core round_test_zero (MachineRoundSlots
 (RoundActive (round_test_task RoundDI 1 0 round_test_zero []))
 (RoundActive (round_test_task RoundDI 0 0 round_test_zero []))
 (RoundReusable RoundReady)) 2 4.
Example cfg_cursor_alone_allows_duplicate_branch_addresses :
 cfg_machine_cursor cfg_duplicate_branch_program cfg_duplicate_branch_state cfg_duplicate_branch_core.
Proof.
 exists [InstructionOccurrence 0 0;InstructionOccurrence 1 0].
 split; [apply perm_swap|]. split; [repeat constructor|].
 apply CfgCursorBranch; reflexivity.
Qed.
Example cfg_duplicate_address_control_is_not_safe :
 ~cfg_control_selection_safe cfg_duplicate_branch_program cfg_duplicate_branch_state cfg_duplicate_branch_core.
Proof.
 intro H; destruct (H 0%nat eq_refl) as [task [Hslot Hold]].
 inversion Hslot; subst task; discriminate.
Qed.
Example cfg_duplicate_address_update_diagnostic :
 cfg_prepare cfg_duplicate_branch_program round_test_model cfg_duplicate_branch_state cfg_duplicate_branch_core=
 RoundCoreUnknown RoundInvalidTask.
Proof. vm_compute; reflexivity. Qed.
Example cfg_duplicate_addresses_are_not_unique :
 ~cfg_pending_address_unique cfg_duplicate_branch_core.
Proof.
 intro H. specialize (H (InstructionOccurrence 0 0) (InstructionOccurrence 1 0)).
 assert (Heq:InstructionOccurrence 0 0=InstructionOccurrence 1 0).
 { apply H; simpl; auto. } discriminate.
Qed.

Example cfg_initial_countdown_fetch_is_supported :
 cfg_fetch_admitted countdown_program countdown_core.
Proof.
 intros instruction Hsource; inversion Hsource; subst instruction.
 split; [reflexivity|exists 4; reflexivity].
Qed.

From WcetProof Require Import CfgFetchAddresses.
Lemma cfg_countdown_source_image_supported : cfg_supported_source_image countdown_program.
Proof.
 intros address instruction Hlookup; unfold countdown_program in Hlookup.
 destruct (address =? 0) eqn:H0; [apply Z.eqb_eq in H0; subst address; inversion Hlookup; split; [reflexivity|exists 4; reflexivity]|].
 destruct (address =? 4) eqn:H4; [apply Z.eqb_eq in H4; subst address; inversion Hlookup; split; [reflexivity|exists 8; reflexivity]|].
 destruct (address =? 8) eqn:H8; [apply Z.eqb_eq in H8; subst address; inversion Hlookup; split; [reflexivity|exists 12; reflexivity]|discriminate].
Qed.
Theorem cfg_countdown_every_prefix_has_an_update after :
 clos_refl_trans _ (cfg_successful_step countdown_program round_test_model)
 (countdown_state,countdown_core) after ->
 exists next prepared,cfg_prepare countdown_program round_test_model (fst after) (snd after)=RoundCoreSuccess (next,prepared).
Proof. apply cfg_initialized_update_progress; exact cfg_countdown_source_image_supported. Qed.
Theorem cfg_duplicate_branch_configuration_is_unreachable :
 ~clos_refl_trans _ (cfg_successful_step cfg_duplicate_branch_program round_test_model)
 (cfg_duplicate_branch_state,machine_round_initial round_test_model round_test_zero 0)
 (cfg_duplicate_branch_state,cfg_duplicate_branch_core).
Proof.
 intro Hrun; apply cfg_duplicate_address_control_is_not_safe.
 exact (cfg_initialized_selection_safe cfg_duplicate_branch_program round_test_model round_test_model round_test_zero 0
 cfg_duplicate_branch_state (cfg_duplicate_branch_state,cfg_duplicate_branch_core) eq_refl Hrun).
Qed.
Lemma cfg_top_source_image_supported : cfg_supported_source_image cfg_top_address_program.
Proof.
 intros address instruction Hlookup; unfold cfg_top_address_program in Hlookup.
 destruct (address =? 4294967288) eqn:Haddr; [|discriminate].
 apply Z.eqb_eq in Haddr; subst address; inversion Hlookup.
 split; [reflexivity|exists 4294967292; reflexivity].
Qed.
Theorem cfg_top_address_every_prefix_has_an_update after :
 clos_refl_trans _ (cfg_successful_step cfg_top_address_program round_test_model)
 (cfg_top_address_state,cfg_top_address_initial) after ->
 exists next prepared,cfg_prepare cfg_top_address_program round_test_model (fst after) (snd after)=RoundCoreSuccess (next,prepared).
Proof. apply cfg_initialized_update_progress; exact cfg_top_source_image_supported. Qed.

From WcetProof Require Import CfgOldestProgress MachineRoundOrdering CfgLiveUniqueness CfgTaskAdmission.
(* Quantify over arbitrary incoming invariant states and actual whole updates. *)
Theorem cfg_countdown_oldest_decode_advances core state published prepared index task :
 cfg_live_unique core -> machine_round_ordered core -> cfg_task_admitted countdown_program task ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)=true ->
 round_core_task_phase task=RoundDI ->
 cfg_prepare countdown_program round_test_model state core=RoundCoreSuccess (published,prepared) ->
 exists after,nth_error (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) index=Some (RoundActive after) /\
 round_core_task_occurrence after=round_core_task_occurrence task /\ round_core_task_phase after=RoundEX.
Proof. apply cfg_oldest_di_prepare_advances. Qed.
Definition cfg_oldest_slot_two_core := round_test_core countdown_file (MachineRoundSlots
 (RoundActive (round_test_task RoundDI 2 8 countdown_file []))
 (RoundActive (round_test_task RoundDI 1 4 countdown_file []))
 (RoundActive (round_test_task RoundDI 0 0 countdown_file []))) 3 12.
Example cfg_oldest_decode_ignores_physical_slot_order :
 machine_round_decode_index (round_core_slots cfg_oldest_slot_two_core)=Some 2%nat.
Proof. vm_compute; reflexivity. Qed.
Example cfg_oldest_slot_two_advances_in_actual_update :
 match cfg_prepare countdown_program round_test_model countdown_state cfg_oldest_slot_two_core with
 | RoundCoreSuccess (_,prepared)=>match round_core_slot2 (round_core_slots (machine_round_prepared_after prepared)) with
   | RoundActive task=>Some (occurrence_number (round_core_task_occurrence task),round_core_task_phase task)
   | _=>None end
 | _=>None end=Some (0%nat,RoundEX).
Proof. vm_compute; reflexivity. Qed.

Theorem cfg_countdown_oldest_eventually_reaches_mem state core index task :
 clos_refl_trans _ (cfg_successful_step countdown_program round_test_model)
 (countdown_state,countdown_core) (state,core) ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)=true ->
 exists finish final,
 clos_refl_trans _ (cfg_successful_step countdown_program round_test_model) (state,core) finish /\
 nth_error (machine_round_slot_list (round_core_slots (snd finish))) index=Some (RoundActive final) /\
 round_core_task_occurrence final=round_core_task_occurrence task /\ round_core_task_phase final=RoundMEM.
Proof.
 apply (cfg_initialized_oldest_eventually_mem countdown_program round_test_model round_test_model countdown_file 0 false false false).
 exact cfg_countdown_source_image_supported.
Qed.

From WcetProof Require Import CfgRetirementEvents CfgLocalTiming.
Theorem cfg_countdown_oldest_eventually_records_retirement state core index task :
 clos_refl_trans _ (cfg_successful_step countdown_program round_test_model)
 (countdown_state,countdown_core) (state,core) ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)=true ->
 exists finish next prepared cache,
 clos_refl_trans _ (cfg_successful_step countdown_program round_test_model) (state,core) finish /\
 cfg_prepare countdown_program round_test_model (fst finish) (snd finish)=RoundCoreSuccess (next,prepared) /\
 order_step countdown_program (fst finish) next /\
 In (RoundRetireObservation (round_core_task_occurrence task) (order_pc next) cache) (machine_round_prepared_events prepared).
Proof.
 apply (cfg_initialized_oldest_eventually_observed countdown_program round_test_model round_test_model countdown_file 0 false false false).
 exact cfg_countdown_source_image_supported.
Qed.
Definition cfg_retiring_with_younger_core := round_test_core countdown_file (MachineRoundSlots
 (RoundActive (round_test_task RoundDI 2 8 countdown_file []))
 (RoundActive (round_test_task RoundDI 1 4 countdown_file []))
 (RoundActive (round_test_task RoundMEM 0 0 countdown_file [(R0,2)]))) 3 12.
Example cfg_retirement_event_uses_occurrence_and_target :
 match cfg_prepare countdown_program round_test_model countdown_state cfg_retiring_with_younger_core with
 | RoundCoreSuccess (_,prepared)=>map (fun event=>match event with
   | RoundRetireObservation occurrence pc _=>Some (occurrence_number occurrence,occurrence_address occurrence,pc)
   | _=>None end) (machine_round_prepared_events prepared)
 | _=>[] end=[Some (0%nat,0,4)].
Proof. vm_compute; reflexivity. Qed.

Definition cfg_retiring_and_fetching_core := round_test_core countdown_file (MachineRoundSlots
 (RoundActive (round_test_task RoundMEM 0 0 countdown_file [(R0,2)]))
 (RoundReusable RoundReady) (RoundReusable RoundReady)) 1 4.
Example cfg_miss_and_retirement_are_both_observed :
 match cfg_prepare countdown_program round_test_model countdown_state cfg_retiring_and_fetching_core with
 | RoundCoreSuccess (_,prepared)=>(CollectingTimedRound.machine_local_prepared_label prepared,
 map (fun event=>match event with
 | RoundFetchObservation occurrence hit=>(occurrence_number occurrence,hit)
 | RoundRetireObservation occurrence _ _=>(occurrence_number occurrence,true) end)
 (machine_round_prepared_events prepared))
 | _=>(LocalRoundTiming.LocalNoAccess,[]) end =
 (LocalRoundTiming.LocalCacheMiss,[(1%nat,false);(0%nat,true)]).
Proof. vm_compute; reflexivity. Qed.

From WcetProof Require Import CfgServiceRealization.
From Stdlib Require Import QArith.
Example cfg_initial_miss_is_operationally_pending delay clock :
 cfg_emitted_pending countdown_program round_test_model delay
 (countdown_state,countdown_core) clock 0%nat clock.
Proof.
 exists (countdown_state,countdown_core),[],[].
 eexists; eexists; eexists; split; [constructor|].
 split; [vm_compute; reflexivity|]. split; reflexivity.
Qed.
Theorem cfg_countdown_oldest_has_timed_retirement delay start departure prefixLabels prefixEvents state core clock index task :
 LocalRoundTiming.local_pending_service
 (cfg_emitted_pending countdown_program round_test_model delay (countdown_state,countdown_core) start)
 departure delay ->
 cfg_completed_trace countdown_program round_test_model delay (countdown_state,countdown_core)
 start prefixLabels prefixEvents (state,core) clock ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)=true ->
 exists after finish labels events pc cache,
 cfg_completed_trace countdown_program round_test_model delay (state,core) clock labels events after finish /\
 In (RoundRetireObservation (round_core_task_occurrence task) pc cache) events /\
 Qle (Qminus finish clock) (LocalRoundTiming.local_round_charge_sum delay labels).
Proof.
 apply (cfg_initialized_oldest_timed_retirement countdown_program round_test_model round_test_model countdown_file 0 false false false).
 exact cfg_countdown_source_image_supported.
Qed.

From WcetProof Require Import CfgExecutionProgress.
Theorem cfg_countdown_every_long_trace_retires_oldest delay start departure prefixLabels prefixEvents state core clock index task :
 LocalRoundTiming.local_pending_service
 (cfg_emitted_pending countdown_program round_test_model delay (countdown_state,countdown_core) start)
 departure delay ->
 cfg_completed_trace countdown_program round_test_model delay (countdown_state,countdown_core)
 start prefixLabels prefixEvents (state,core) clock ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)=true ->
 exists rounds pc cache,forall otherClock labels events after finish,
 cfg_completed_trace countdown_program round_test_model delay (state,core) otherClock labels events after finish ->
 (rounds<=length labels)%nat ->
 In (RoundRetireObservation (round_core_task_occurrence task) pc cache) events.
Proof.
 apply (cfg_oldest_retirement_in_every_long_trace countdown_program round_test_model round_test_model countdown_file 0 false false false).
 exact cfg_countdown_source_image_supported.
Qed.

From WcetProof Require Import CfgSourceProjection.
Open Scope Z_scope.
Definition cfg_self_branch_mem := round_test_core round_test_zero (MachineRoundSlots
 (RoundActive (round_test_task RoundMEM 0 0 round_test_zero [(R15,0)]))
 (RoundReusable RoundReady) (RoundReusable RoundReady)) 1 4.
Example cfg_self_branch_commits_despite_unchanged_state :
 cfg_commits cfg_self_branch_mem=true /\
 exists prepared,cfg_prepare cfg_duplicate_branch_program round_test_model
 cfg_duplicate_branch_state cfg_self_branch_mem=RoundCoreSuccess (cfg_duplicate_branch_state,prepared).
Proof. split; [reflexivity|vm_compute; eexists; reflexivity]. Qed.
Example cfg_self_branch_is_one_source_visit :
 cfg_source_visits cfg_duplicate_branch_program cfg_duplicate_branch_state [0] cfg_duplicate_branch_state.
Proof. econstructor; [reflexivity|constructor]. Qed.
Example cfg_initial_fetch_does_not_commit : cfg_commits countdown_core=false.
Proof. reflexivity. Qed.
Theorem cfg_countdown_timed_trace_has_source_visits delay before clock labels events after finish :
 cfg_completed_trace countdown_program round_test_model delay before clock labels events after finish ->
 exists visits,cfg_trace_visits countdown_program round_test_model delay before visits after /\
 cfg_source_visits countdown_program (fst before) visits (fst after).
Proof.
 intro H; destruct (cfg_completed_trace_has_visits _ _ _ _ _ _ _ _ _ H) as [visits Hvisits].
 exists visits; split; [exact Hvisits|eapply cfg_trace_visits_source_sound; exact Hvisits].
Qed.
