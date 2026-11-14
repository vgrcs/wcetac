(* SPDX-License-Identifier: BSD-3-Clause
   Scheduling progress for the oldest live occurrence. Phase ranks express
   advancement only, not per-instruction timing charges or traversal counts. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineRoundOrdering
 MachineRoundProgress ComparisonRound CfgRound CfgLiveUniqueness CfgPipelineOrder
 BranchFlagDependencies MachineComparisonCommit CfgStageProgress CfgTaskAdmission.
Import ListNotations.
Local Open Scope nat_scope.

Theorem cfg_oldest_phase_dominates core index task :
 cfg_live_unique core -> machine_round_ordered core ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 comparison_retirement_oldest task (round_core_slots core)=true ->
 forall other,In (RoundActive other) (machine_round_slot_list (round_core_slots core)) ->
 machine_round_phase_rank (round_core_task_phase other)<=machine_round_phase_rank (round_core_task_phase task).
Proof.
 intros Hunique Horder Hslot Hold other Hin.
 assert (Hle:occurrence_number (round_core_task_occurrence task)<=occurrence_number (round_core_task_occurrence other)).
 { unfold comparison_retirement_oldest in Hold; rewrite forallb_forall in Hold.
   apply Nat.leb_le,Hold; apply branch_pending_active; exact Hin. }
 destruct (Nat.eq_dec (occurrence_number (round_core_task_occurrence task)) (occurrence_number (round_core_task_occurrence other))) as [Heq|Hneq].
 - destruct (In_nth_error _ _ Hin) as [other_index Hother].
   assert (Hi:index=other_index) by (eapply Hunique; [apply cfg_live_at_active; exact Hslot|apply cfg_live_at_active; exact Hother|exact Heq]).
   subst other_index; rewrite Hslot in Hother; inversion Hother; subst other; reflexivity.
 - apply Horder; [eapply nth_error_In; exact Hslot|exact Hin|].
   unfold machine_round_task_serial; lia.
Qed.
Theorem cfg_oldest_di_selected core index task :
 cfg_live_unique core ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 comparison_retirement_oldest task (round_core_slots core)=true -> round_core_task_phase task=RoundDI ->
 machine_round_chosen (machine_round_decode_index (round_core_slots core)) index=true.
Proof.
 intros Hunique Hslot Hold Hphase.
 unfold machine_round_decode_index.
 destruct (machine_round_oldest_di (machine_round_slot_list (round_core_slots core)) 0) as [[chosen age]|] eqn:Hdi.
 - destruct (machine_round_oldest_di_exact _ _ _ _ Hdi) as [offset [other [Hindex [Hother [Hotherphase Hage]]]]].
   simpl in Hindex; subst offset.
   pose proof (machine_round_oldest_di_minimum _ _ _ _ Hdi task (nth_error_In _ _ Hslot) Hphase) as Hminimum.
   assert (Hle:occurrence_number (round_core_task_occurrence task)<=occurrence_number (round_core_task_occurrence other)).
   { unfold comparison_retirement_oldest in Hold; rewrite forallb_forall in Hold.
     apply Nat.leb_le,Hold; apply branch_pending_active; eapply nth_error_In; exact Hother. }
   assert (Hi:index=chosen).
   { eapply Hunique; [apply cfg_live_at_active; exact Hslot|apply cfg_live_at_active; exact Hother|].
     unfold machine_round_task_serial in Hage,Hminimum; lia. }
   subst chosen; cbn [option_map fst machine_round_chosen]; apply Nat.eqb_refl.
 - pose proof (machine_round_oldest_di_none _ _ Hdi) as Hnone.
   rewrite Forall_forall in Hnone; specialize (Hnone _ (nth_error_In _ _ Hslot)).
   cbn [machine_round_is_phase] in Hnone; rewrite Hphase in Hnone; discriminate.
Qed.
Theorem cfg_oldest_di_dependencies_clear program core index task keys :
 cfg_live_unique core -> machine_round_ordered core ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 comparison_retirement_oldest task (round_core_slots core)=true -> round_core_task_phase task=RoundDI ->
 comparison_round_clear program core keys=true.
Proof.
 intros Hunique Horder Hslot Hold Hphase.
 unfold comparison_round_clear; apply forallb_forall; intros slot Hin.
 destruct slot as [reuse|other]; [apply forallb_forall; intros; reflexivity|].
 pose proof (cfg_oldest_phase_dominates _ _ _ Hunique Horder Hslot Hold other Hin) as Hrank.
 rewrite Hphase in Hrank; unfold comparison_round_reservations.
 destruct (round_core_task_phase other); simpl in Hrank; try lia; apply forallb_forall; intros; reflexivity.
Qed.
Theorem cfg_oldest_flags_clear program core task :
 comparison_retirement_oldest task (round_core_slots core)=true ->
 branch_machine_flags_clear program (occurrence_number (round_core_task_occurrence task)) (round_core_slots core)=true.
Proof.
 unfold comparison_retirement_oldest,branch_machine_flags_clear,branch_flags_clear.
 rewrite !forallb_forall. intros Hold other Hin; specialize (Hold other Hin); apply Nat.leb_le in Hold.
 unfold branch_flag_clear_one.
 assert (Hlt:(occurrence_number other <? occurrence_number (round_core_task_occurrence task))=false) by (apply Nat.ltb_ge; exact Hold).
 rewrite Hlt; reflexivity.
Qed.

Theorem cfg_oldest_di_slot_advances program parameters state core index task output :
 cfg_live_unique core -> machine_round_ordered core -> cfg_task_admitted program task ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 comparison_retirement_oldest task (round_core_slots core)=true -> round_core_task_phase task=RoundDI ->
 cfg_slot program (comparison_round_model program parameters) state core None None index (RoundActive task)=RoundCoreSuccess output ->
 exists after,machine_round_output_slot output=RoundActive after /\
 round_core_task_occurrence after=round_core_task_occurrence task /\ round_core_task_phase after=RoundEX.
Proof.
 intros Hunique Horder [[instruction [Hlookup Hsupported]] Hsaved] Hslot Hold Hphase Hstep.
 pose proof (cfg_oldest_di_selected _ _ _ Hunique Hslot Hold Hphase) as Hchosen.
 pose proof (cfg_oldest_flags_clear program core task Hold) as Hflags.
 assert (Hclear:forall keys,comparison_round_clear program core keys=true).
 { intro keys; eapply cfg_oldest_di_dependencies_clear; eauto. }
 unfold cfg_slot in Hstep; cbn [machine_round_chosen] in Hstep.
 unfold cfg_is_branch,CollectingBranchBoundary.branch_supported in Hstep; rewrite Hlookup in Hstep.
 destruct instruction as [base|condition target].
 - unfold comparison_round_other_slot in Hstep; rewrite Hlookup in Hstep.
   unfold comparison_round_base_stage in Hstep.
   destruct (comparison_round_keys (AssemblyOrderSemantics.OrderBase base)) as [keys|] eqn:Hkeys; try discriminate.
   destruct (AssemblyOrderSemantics.order_comparison base) as [comparison|].
   + unfold comparison_round_comparison_stage in Hstep; rewrite Hphase,Hchosen,Hclear in Hstep.
     inversion Hstep; subst output; eexists; repeat split; reflexivity.
   + rewrite Hphase,Hchosen,Hclear in Hstep.
     inversion Hstep; subst output; eexists; repeat split; reflexivity.
 - unfold cfg_branch_stage in Hstep; rewrite Hphase,Hchosen,Hflags in Hstep.
   cbn [andb] in Hstep.
   destruct (BranchControlEffects.branch_decode_effect program (round_core_task_occurrence task) state) as [[captured next]|] eqn:Hdecode; try discriminate.
   inversion Hstep; subst output; eexists; repeat split; reflexivity.
Qed.
Theorem cfg_oldest_di_has_advancing_successor program parameters state core index task :
 cfg_live_unique core -> machine_round_ordered core -> cfg_task_admitted program task ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 comparison_retirement_oldest task (round_core_slots core)=true -> round_core_task_phase task=RoundDI ->
 exists output after,
 cfg_slot program (comparison_round_model program parameters) state core None None index (RoundActive task)=RoundCoreSuccess output /\
 machine_round_output_slot output=RoundActive after /\
 round_core_task_occurrence after=round_core_task_occurrence task /\ round_core_task_phase after=RoundEX.
Proof.
 intros Hunique Horder Hadmit Hslot Hold Hphase.
 destruct (cfg_nonretiring_slot_progress program parameters state core index task Hadmit ltac:(rewrite Hphase; discriminate)) as [output [Hstep _]].
 destruct (cfg_oldest_di_slot_advances _ _ _ _ _ _ _ Hunique Horder Hadmit Hslot Hold Hphase Hstep) as [after Hafter].
 exists output,after; auto.
Qed.

From WcetProof Require Import MachineRoundStructure CfgRetirementProgress.
Lemma cfg_find_all_false predicate slots start :
 (forall slot,In slot slots -> predicate slot=false) -> machine_round_find_slot predicate slots start=None.
Proof.
 revert start; induction slots as [|head tail IH]; intros start Hall; [reflexivity|].
 cbn [machine_round_find_slot]; rewrite Hall by (left; reflexivity).
 apply IH; intros; apply Hall; right; assumption.
Qed.
Lemma cfg_oldest_di_no_retirement core index task :
 cfg_live_unique core -> machine_round_ordered core ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 comparison_retirement_oldest task (round_core_slots core)=true -> round_core_task_phase task=RoundDI ->
 machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0=None.
Proof.
 intros Hunique Horder Hslot Hold Hphase; apply cfg_find_all_false; intros slot Hin.
 destruct slot as [reuse|other]; [reflexivity|].
 pose proof (cfg_oldest_phase_dominates _ _ _ Hunique Horder Hslot Hold other Hin) as Hrank.
 rewrite Hphase in Hrank; unfold cfg_mem; destruct (round_core_task_phase other); simpl in *; try lia; reflexivity.
Qed.

Lemma cfg_assemble_kept_slot program model state core next retiring retired selected published prepared index task :
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 (selected=None \/ machine_round_chosen selected index=true) ->
 cfg_assemble program model state core next retiring retired selected=RoundCoreSuccess (published,prepared) ->
 exists output,
 cfg_slot program model state core retiring retired index (RoundActive task)=RoundCoreSuccess output /\
 nth_error (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) index=Some (machine_round_output_slot output).
Proof.
 intros Hslot Hkeep.
 pose proof (machine_round_reuse_never_selects_active _ _ _ Hslot) as Hreuse.
 unfold cfg_assemble.
 destruct (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>comparison_round_issue program model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end) as [issue|reason]; try discriminate.
 destruct (cfg_slot program model state core retiring retired 0 (round_core_slot0 (round_core_slots core))) as [first|reason] eqn:Hfirst; try discriminate.
 destruct (cfg_slot program model state core retiring retired 1 (round_core_slot1 (round_core_slots core))) as [second|reason] eqn:Hsecond; try discriminate.
 destruct (cfg_slot program model state core retiring retired 2 (round_core_slot2 (round_core_slots core))) as [third|reason] eqn:Hthird; try discriminate.
 intro H; inversion H; subst published prepared.
 destruct index as [|[|[|index]]]; cbn [machine_round_slot_list nth_error] in Hslot; try (destruct index; discriminate).
 all: injection Hslot as Htask.
 - exists first; split; [rewrite <-Htask; exact Hfirst|].
   destruct Hkeep as [->|Hkeep]; [|destruct selected; try discriminate];
   cbn [cfg_control_finish cfg_flush_slots machine_round_publish_preparation machine_round_prepared_after round_core_slots machine_round_slot_list round_core_slot0 nth_error]; rewrite ?Hkeep,Hreuse; reflexivity.
 - exists second; split; [rewrite <-Htask; exact Hsecond|].
   destruct Hkeep as [->|Hkeep]; [|destruct selected; try discriminate];
   cbn [cfg_control_finish cfg_flush_slots machine_round_publish_preparation machine_round_prepared_after round_core_slots machine_round_slot_list round_core_slot1 nth_error]; rewrite ?Hkeep,Hreuse; reflexivity.
 - exists third; split; [rewrite <-Htask; exact Hthird|].
   destruct Hkeep as [->|Hkeep]; [|destruct selected; try discriminate];
   cbn [cfg_control_finish cfg_flush_slots machine_round_publish_preparation machine_round_prepared_after round_core_slots machine_round_slot_list round_core_slot2 nth_error]; rewrite ?Hkeep,Hreuse; reflexivity.
Qed.
Theorem cfg_oldest_di_prepare_advances program parameters state core published prepared index task :
 cfg_live_unique core -> machine_round_ordered core -> cfg_task_admitted program task ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 comparison_retirement_oldest task (round_core_slots core)=true -> round_core_task_phase task=RoundDI ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 exists after,nth_error (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) index=Some (RoundActive after) /\
 round_core_task_occurrence after=round_core_task_occurrence task /\ round_core_task_phase after=RoundEX.
Proof.
 intros Hunique Horder Hadmit Hslot Hold Hphase Hstep.
 pose proof (cfg_oldest_di_no_retirement _ _ _ Hunique Horder Hslot Hold Hphase) as Hnone.
 assert (Hkeep:cfg_selected_control program state core=None \/ machine_round_chosen (cfg_selected_control program state core) index=true).
 { destruct (cfg_selected_control program state core) as [selected|] eqn:Hselected; [right|left; reflexivity].
   destruct (cfg_selected_control_oldest _ _ _ _ _ _ _ Hselected Hstep) as [other [Hother Hotherold]].
   assert (Heq:index=selected) by (eapply cfg_two_oldest_same_slot; eauto).
   subst selected; unfold machine_round_chosen; apply Nat.eqb_refl. }
 unfold cfg_prepare in Hstep.
 destruct (match cfg_selected_control program state core with
 | None=>true | Some selected=>match nth_error (machine_round_slot_list (round_core_slots core)) selected with
   | Some (RoundActive other)=>comparison_retirement_oldest other (round_core_slots core) | _=>false end end); try discriminate.
 rewrite Hnone in Hstep.
 destruct (cfg_assemble_kept_slot _ _ _ _ _ _ _ _ _ _ _ _ Hslot Hkeep Hstep) as [output [Houtput Hpublished]].
 destruct (cfg_oldest_di_slot_advances _ _ _ _ _ _ _ Hunique Horder Hadmit Hslot Hold Hphase Houtput) as [after [Hafter [Hocc Hnext]]].
 exists after; rewrite Hafter in Hpublished; auto.
Qed.

Lemma cfg_oldest_nonmem_no_retirement core index task :
 cfg_live_unique core -> machine_round_ordered core ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 comparison_retirement_oldest task (round_core_slots core)=true -> round_core_task_phase task<>RoundMEM ->
 machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0=None.
Proof.
 intros Hunique Horder Hslot Hold Hphase; apply cfg_find_all_false; intros slot Hin.
 destruct slot as [reuse|other]; [reflexivity|].
 pose proof (cfg_oldest_phase_dominates _ _ _ Hunique Horder Hslot Hold other Hin) as Hrank.
 unfold cfg_mem; destruct (round_core_task_phase task); try contradiction;
 destruct (round_core_task_phase other); simpl in *; try lia; reflexivity.
Qed.
Lemma cfg_nonretiring_slot_shape program model state core index task output after :
 cfg_slot program model state core None None index (RoundActive task)=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after -> cfg_order_shape core index task after.
Proof.
 unfold cfg_slot; cbn [machine_round_chosen]. destruct (cfg_is_branch program task).
 - apply cfg_branch_order_shape.
 - apply cfg_other_order_shape.
Qed.
Theorem cfg_oldest_nonmem_prepare_advances program parameters state core published prepared index task :
 cfg_live_unique core -> machine_round_ordered core -> cfg_task_admitted program task ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 comparison_retirement_oldest task (round_core_slots core)=true -> round_core_task_phase task<>RoundMEM ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 exists after,nth_error (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) index=Some (RoundActive after) /\
 round_core_task_occurrence after=round_core_task_occurrence task /\
 machine_round_phase_rank (round_core_task_phase after)=S (machine_round_phase_rank (round_core_task_phase task)).
Proof.
 intros Hunique Horder Hadmit Hslot Hold Hphase Hstep.
 destruct (machine_round_phase_eqb (round_core_task_phase task) RoundDI) eqn:Hdi.
 - assert (HphaseDI:round_core_task_phase task=RoundDI) by (destruct (round_core_task_phase task); try discriminate; reflexivity).
   destruct (cfg_oldest_di_prepare_advances _ _ _ _ _ _ _ _ Hunique Horder Hadmit Hslot Hold HphaseDI Hstep) as [after [Hafter [Hocc Hnext]]].
   exists after; repeat split; auto. rewrite Hnext,HphaseDI; reflexivity.
 - pose proof (cfg_oldest_nonmem_no_retirement _ _ _ Hunique Horder Hslot Hold Hphase) as Hnone.
   assert (Hkeep:cfg_selected_control program state core=None \/ machine_round_chosen (cfg_selected_control program state core) index=true).
   { destruct (cfg_selected_control program state core) as [selected|] eqn:Hselected; [right|left; reflexivity].
     destruct (cfg_selected_control_oldest _ _ _ _ _ _ _ Hselected Hstep) as [other [Hother Hotherold]].
     assert (Heq:index=selected) by (eapply cfg_two_oldest_same_slot; eauto).
     subst selected; unfold machine_round_chosen; apply Nat.eqb_refl. }
   unfold cfg_prepare in Hstep.
   destruct (match cfg_selected_control program state core with
   | None=>true | Some selected=>match nth_error (machine_round_slot_list (round_core_slots core)) selected with
     | Some (RoundActive other)=>comparison_retirement_oldest other (round_core_slots core) | _=>false end end); try discriminate.
   rewrite Hnone in Hstep.
   destruct (cfg_assemble_kept_slot _ _ _ _ _ _ _ _ _ _ _ _ Hslot Hkeep Hstep) as [output [Houtput Hpublished]].
   pose proof (CfgLiveAccounting.cfg_slot_live_exact _ _ _ _ _ _ _ _ _ Houtput) as Hlive.
   destruct (machine_round_output_slot output) as [reuse|after] eqn:Hafter; [discriminate|].
   pose proof (cfg_nonretiring_slot_shape _ _ _ _ _ _ _ _ Houtput Hafter) as [Hocc Hshape].
   exists after; split; [exact Hpublished|]. split; [exact Hocc|].
   destruct (round_core_task_phase task); try contradiction; try discriminate;
   rewrite Hshape; reflexivity.
Qed.

From WcetProof Require Import CfgOccurrenceOrigin CfgFreshness.
Theorem cfg_surviving_oldest_stays_oldest program parameters state core published prepared task after :
 cfg_fresh core ->
 In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
 comparison_retirement_oldest task (round_core_slots core)=true ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 round_core_task_occurrence after=round_core_task_occurrence task ->
 comparison_retirement_oldest after (round_core_slots (machine_round_prepared_after prepared))=true.
Proof.
 intros Hfresh Hin Hold Hstep Hocc.
 pose proof (cfg_prepare_occurrence_origins _ _ _ _ _ _ Hstep) as Horigins.
 unfold comparison_retirement_oldest in *; rewrite forallb_forall in *.
 intros other Hother; rewrite Hocc; apply Nat.leb_le.
 destruct (cfg_pending_origins _ _ _ Horigins Hother) as [Hprevious|[Hserial Haddress]].
 - apply Nat.leb_le,Hold; exact Hprevious.
 - rewrite Hserial. pose proof (cfg_pending_fresh core (round_core_task_occurrence task) Hfresh (@branch_pending_active _ _ Hin)); lia.
Qed.

From Stdlib Require Import Relation_Operators.
From WcetProof Require Import AssemblyValueSemantics AssemblyOrderSemantics CfgFetchAddresses
 CfgSequentialCursor CfgResourceSeparation.
(* This induction is over the fixed pipeline phase distance, never a CFG loop
   bound or producer worklist budget. Service completion is a separate adapter. *)
Theorem cfg_initialized_oldest_reaches_mem program parameters model file entry zero signed unsigned remaining :
 cfg_supported_source_image program ->
 forall state core index task,
 clos_refl_trans _ (cfg_successful_step program parameters)
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) (state,core) ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 comparison_retirement_oldest task (round_core_slots core)=true ->
 machine_round_phase_rank (round_core_task_phase task)+remaining=3 ->
 exists finish final,
 clos_refl_trans _ (cfg_successful_step program parameters) (state,core) finish /\
 nth_error (machine_round_slot_list (round_core_slots (snd finish))) index=Some (RoundActive final) /\
 round_core_task_occurrence final=round_core_task_occurrence task /\ round_core_task_phase final=RoundMEM.
Proof.
 intro Himage; induction remaining as [|remaining IH]; intros state core index task Hrun Hslot Hold Hdistance.
 - exists (state,core),task; split; [apply rt_refl|]. repeat split; auto.
   destruct (round_core_task_phase task); simpl in Hdistance; try lia; reflexivity.
 - assert (Hnonmem:round_core_task_phase task<>RoundMEM) by (intro H; rewrite H in Hdistance; simpl in Hdistance; lia).
   pose proof (cfg_cursor_invariant_prefix _ _ _ _ Hrun (cfg_cursor_invariant_initial _ _ _ _ _ eq_refl)) as [Hfresh [Hunique Hcursor]].
   pose proof (cfg_prefix_pipeline_order _ _ _ _ Hrun (cfg_initial_pipeline_order _ _ _)) as [_ [Hordered _]].
   pose proof (cfg_prefix_sources _ _ _ _ Hrun (cfg_initial_sources _ _ _ _)) as Hsources.
   pose proof (cfg_live_source _ _ _ _ Hsources Hslot) as Hadmit.
   destruct (cfg_initialized_update_progress _ _ _ _ _ _ _ _ _ Himage Hrun) as [next [prepared Hstep]].
   destruct (cfg_oldest_nonmem_prepare_advances _ _ _ _ _ _ _ _ Hunique Hordered Hadmit Hslot Hold Hnonmem Hstep) as [advanced [Hadvanced [Hocc Hrank]]].
   assert (Hsingle:cfg_successful_step program parameters (state,core) (next,machine_round_prepared_after prepared)).
   { exists prepared; split; [exact Hstep|reflexivity]. }
   assert (HrunNext:clos_refl_trans _ (cfg_successful_step program parameters)
     (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry)
     (next,machine_round_prepared_after prepared)).
   { eapply rt_trans; [exact Hrun|apply rt_step; exact Hsingle]. }
   assert (HoldNext:comparison_retirement_oldest advanced (round_core_slots (machine_round_prepared_after prepared))=true).
   { eapply cfg_surviving_oldest_stays_oldest; [exact Hfresh|eapply nth_error_In; exact Hslot|exact Hold|exact Hstep|exact Hocc]. }
   destruct (IH next (machine_round_prepared_after prepared) index advanced HrunNext Hadvanced HoldNext ltac:(lia)) as [finish [final [Hpath [Hfinal [Hidentity Hmem]]]]].
   exists finish,final; split.
   + eapply rt_trans; [apply rt_step; exact Hsingle|exact Hpath].
   + repeat split; auto. rewrite Hidentity,Hocc; reflexivity.
Qed.

Corollary cfg_initialized_oldest_eventually_mem program parameters model file entry zero signed unsigned state core index task :
 cfg_supported_source_image program ->
 clos_refl_trans _ (cfg_successful_step program parameters)
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) (state,core) ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 comparison_retirement_oldest task (round_core_slots core)=true ->
 exists finish final,
 clos_refl_trans _ (cfg_successful_step program parameters) (state,core) finish /\
 nth_error (machine_round_slot_list (round_core_slots (snd finish))) index=Some (RoundActive final) /\
 round_core_task_occurrence final=round_core_task_occurrence task /\ round_core_task_phase final=RoundMEM.
Proof.
 intros Himage Hrun Hslot Hold.
 eapply (cfg_initialized_oldest_reaches_mem program parameters model file entry zero signed unsigned
 (3-machine_round_phase_rank (round_core_task_phase task)) Himage); eauto.
 destruct (round_core_task_phase task); reflexivity.
Qed.
