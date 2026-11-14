(* SPDX-License-Identifier: BSD-3-Clause
   Oldest-instruction advancement under the unchanged mixed pipeline rules.
   Phase advancement is distinct from elapsed costs and traversal counts. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineRoundOrdering
 MachineRoundProgress ComparisonRound CfgRound CfgLiveUniqueness CfgPipelineOrder
 BranchFlagDependencies MachineComparisonCommit CfgOldestProgress AssemblyMemoryCFG
 AssemblyOrderSemantics MemoryPipelineRound MemoryPipelineProgress.
Import ListNotations.
Local Open Scope nat_scope.
Theorem memory_oldest_di_dependencies_clear p core index task keys :
 cfg_live_unique core -> machine_round_ordered core ->
 nth_error(machine_round_slot_list(round_core_slots core)) index=Some(RoundActive task) ->
 comparison_retirement_oldest task(round_core_slots core)=true -> round_core_task_phase task=RoundDI ->
 memory_pipeline_clear p core keys=true.
Proof.
 intros Hunique Horder Hslot Hold Hphase.
 unfold memory_pipeline_clear; apply forallb_forall; intros slot Hin.
 destruct slot as [reuse|other]; [apply forallb_forall;intros;reflexivity|].
 pose proof(cfg_oldest_phase_dominates _ _ _ Hunique Horder Hslot Hold other Hin) as Hrank.
 rewrite Hphase in Hrank; unfold memory_pipeline_reservations.
 destruct(round_core_task_phase other); simpl in Hrank; try lia; apply forallb_forall;intros;reflexivity.
Qed.
Theorem memory_oldest_flags_clear p core task :
 comparison_retirement_oldest task(round_core_slots core)=true ->
 memory_pipeline_flags_clear p (occurrence_number(round_core_task_occurrence task))core=true.
Proof.
 intros Hold; unfold memory_pipeline_flags_clear; apply forallb_forall; intros slot Hin.
 destruct slot as [reuse|other]; [reflexivity|].
 unfold comparison_retirement_oldest in Hold; rewrite forallb_forall in Hold.
 specialize(Hold _ (branch_pending_active Hin)); apply Nat.leb_le in Hold.
 assert(Hlt:(occurrence_number(round_core_task_occurrence other) <? occurrence_number(round_core_task_occurrence task))=false)
 by(apply Nat.ltb_ge;exact Hold).
 rewrite Hlt; reflexivity.
Qed.
Theorem memory_oldest_di_slot_advances p parameters state core index task output :
 cfg_live_unique core -> machine_round_ordered core -> memory_pipeline_task_admitted p task ->
 nth_error(machine_round_slot_list(round_core_slots core)) index=Some(RoundActive task) ->
 comparison_retirement_oldest task(round_core_slots core)=true -> round_core_task_phase task=RoundDI ->
 memory_pipeline_slot p (comparison_round_model(memory_pipeline_order_image p)parameters)state core None None index(RoundActive task)=RoundCoreSuccess output ->
 exists after,machine_round_output_slot output=RoundActive after /\
 round_core_task_occurrence after=round_core_task_occurrence task /\ round_core_task_phase after=RoundEX.
Proof.
 intros Hunique Horder [[ins [Hi Had]] Hpc] Hslot Hold Hphase Hstep.
 pose proof(cfg_oldest_di_selected _ _ _ Hunique Hslot Hold Hphase) as Hchosen.
 pose proof(memory_oldest_flags_clear p core task Hold) as Hflags.
 assert(Hclear:forall keys,memory_pipeline_clear p core keys=true) by(intros;eapply memory_oldest_di_dependencies_clear;eauto).
 unfold memory_pipeline_slot,memory_pipeline_other_slot in Hstep; cbn [machine_round_chosen] in Hstep; rewrite Hi in Hstep.
 destruct ins as [[base|condition target]|access].
 - destruct(memory_pipeline_keys(MemoryCfgOrder(OrderBase base))); try discriminate.
   rewrite Hphase,Hchosen,Hclear in Hstep; inversion Hstep; eexists; repeat split;reflexivity.
 - unfold memory_pipeline_branch in Hstep; rewrite Hphase,Hchosen,Hflags in Hstep; cbn [andb] in Hstep.
   destruct(BranchControlEffects.branch_decode_effect _ _ _) as [[captured next]|]; try discriminate.
   inversion Hstep; eexists;repeat split;reflexivity.
 - destruct(memory_pipeline_keys(MemoryCfgAccess access)); try discriminate.
   rewrite Hphase,Hchosen,Hclear in Hstep; inversion Hstep; eexists;repeat split;reflexivity.
Qed.
Theorem memory_oldest_di_has_advancing_successor p parameters state core index task :
 cfg_live_unique core -> machine_round_ordered core -> memory_pipeline_task_admitted p task ->
 nth_error(machine_round_slot_list(round_core_slots core)) index=Some(RoundActive task) ->
 comparison_retirement_oldest task(round_core_slots core)=true -> round_core_task_phase task=RoundDI ->
 exists output after,
 memory_pipeline_slot p (comparison_round_model(memory_pipeline_order_image p)parameters)state core None None index(RoundActive task)=RoundCoreSuccess output /\
 machine_round_output_slot output=RoundActive after /\ round_core_task_occurrence after=round_core_task_occurrence task /\ round_core_task_phase after=RoundEX.
Proof.
 intros Hunique Horder Had Hslot Hold Hphase.
 destruct(memory_pipeline_nonmem_progress p parameters state core index task Had ltac:(rewrite Hphase;discriminate)) as [output [Hstep _]].
 assert(Hslotstep:memory_pipeline_slot p (comparison_round_model(memory_pipeline_order_image p)parameters)state core None None index(RoundActive task)=RoundCoreSuccess output) by(exact Hstep).
 destruct(memory_oldest_di_slot_advances _ _ _ _ _ _ _ Hunique Horder Had Hslot Hold Hphase Hslotstep) as [after Hafter].
 exists output,after;auto.
Qed.

From WcetProof Require Import MachineRoundStructure MemoryPipelineUnique.
Lemma memory_assemble_kept_slot p model state core next retiring retired selected published prepared index task :
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 (selected=None \/ machine_round_chosen selected index=true) ->
 memory_pipeline_assemble p model state core next retiring retired selected=RoundCoreSuccess (published,prepared) ->
 exists output,
 memory_pipeline_slot p model (fst state) core retiring retired index (RoundActive task)=RoundCoreSuccess output /\
 nth_error (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) index=Some (machine_round_output_slot output).
Proof.
 intros Hslot Hkeep.
 pose proof (machine_round_reuse_never_selects_active _ _ _ Hslot) as Hreuse.
 unfold memory_pipeline_assemble.
 destruct (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>memory_pipeline_issue p model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end) as [issue|reason]; try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 0 (round_core_slot0 (round_core_slots core))) as [first|reason] eqn:Hfirst; try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 1 (round_core_slot1 (round_core_slots core))) as [second|reason] eqn:Hsecond; try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 2 (round_core_slot2 (round_core_slots core))) as [third|reason] eqn:Hthird; try discriminate.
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
Theorem memory_oldest_di_prepare_advances p parameters state core published prepared index task :
 cfg_live_unique core -> machine_round_ordered core -> memory_pipeline_task_admitted p task ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 comparison_retirement_oldest task (round_core_slots core)=true -> round_core_task_phase task=RoundDI ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 exists after,nth_error (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) index=Some (RoundActive after) /\
 round_core_task_occurrence after=round_core_task_occurrence task /\ round_core_task_phase after=RoundEX.
Proof.
 intros Hunique Horder Hadmit Hslot Hold Hphase Hstep.
 pose proof (cfg_oldest_di_no_retirement _ _ _ Hunique Horder Hslot Hold Hphase) as Hnone.
 assert (Hkeep:cfg_selected_control(memory_pipeline_order_image p)(fst state)core=None \/ machine_round_chosen (cfg_selected_control(memory_pipeline_order_image p)(fst state)core) index=true).
 { destruct (cfg_selected_control(memory_pipeline_order_image p)(fst state)core) as [selected|] eqn:Hselected; [right|left; reflexivity].
   destruct (memory_selected_control_oldest _ _ _ _ _ _ _ Hselected Hstep) as [other [Hother Hotherold]].
   assert (Heq:index=selected) by (eapply cfg_two_oldest_same_slot; eauto).
   subst selected; unfold machine_round_chosen; apply Nat.eqb_refl. }
 unfold memory_pipeline_prepare in Hstep.
 destruct (match cfg_selected_control(memory_pipeline_order_image p)(fst state)core with
 | None=>true | Some selected=>match nth_error (machine_round_slot_list (round_core_slots core)) selected with
   | Some (RoundActive other)=>comparison_retirement_oldest other (round_core_slots core) | _=>false end end); try discriminate.
 rewrite Hnone in Hstep.
 destruct (memory_assemble_kept_slot _ _ _ _ _ _ _ _ _ _ _ _ Hslot Hkeep Hstep) as [output [Houtput Hpublished]].
 destruct (memory_oldest_di_slot_advances _ _ _ _ _ _ _ Hunique Horder Hadmit Hslot Hold Hphase Houtput) as [after [Hafter [Hocc Hnext]]].
 exists after; rewrite Hafter in Hpublished; auto.
Qed.


From WcetProof Require Import MemoryPipelineLive MemoryPipelineOrder.
Lemma memory_nonretiring_slot_shape p model state core index task output after :
 memory_pipeline_slot p model state core None None index(RoundActive task)=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after -> cfg_order_shape core index task after.
Proof.
 unfold memory_pipeline_slot; cbn [machine_round_chosen].
 unfold memory_pipeline_other_slot,memory_pipeline_branch,comparison_round_base_stage,
 comparison_round_comparison_stage,machine_round_advance_slot.
 intro H; repeat match goal with
 |H:context[match ?x with _=>_ end] |- _=>destruct x eqn:?;simpl in H;try discriminate end;
 inversion H;subst;intro Ho;inversion Ho;subst.
 all: unfold cfg_order_shape; simpl;split;[reflexivity|].
 all: repeat match goal with Hphase:round_core_task_phase ?task = ?phase |- context[round_core_task_phase ?task]=>rewrite Hphase end.
 all: repeat match goal with Hg:_ && _ = true |- _=>apply andb_true_iff in Hg as [? ?] end;auto.
Qed.
Theorem memory_oldest_nonmem_prepare_advances p parameters state core published prepared index task :
 cfg_live_unique core -> machine_round_ordered core -> memory_pipeline_task_admitted p task ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 comparison_retirement_oldest task (round_core_slots core)=true -> round_core_task_phase task<>RoundMEM ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 exists after,nth_error (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) index=Some (RoundActive after) /\
 round_core_task_occurrence after=round_core_task_occurrence task /\
 machine_round_phase_rank (round_core_task_phase after)=S (machine_round_phase_rank (round_core_task_phase task)).
Proof.
 intros Hunique Horder Hadmit Hslot Hold Hphase Hstep.
 destruct (machine_round_phase_eqb (round_core_task_phase task) RoundDI) eqn:Hdi.
 - assert (HphaseDI:round_core_task_phase task=RoundDI) by (destruct (round_core_task_phase task); try discriminate; reflexivity).
   destruct (memory_oldest_di_prepare_advances _ _ _ _ _ _ _ _ Hunique Horder Hadmit Hslot Hold HphaseDI Hstep) as [after [Hafter [Hocc Hnext]]].
   exists after; repeat split; auto. rewrite Hnext,HphaseDI; reflexivity.
 - pose proof (cfg_oldest_nonmem_no_retirement _ _ _ Hunique Horder Hslot Hold Hphase) as Hnone.
   assert (Hkeep:cfg_selected_control(memory_pipeline_order_image p)(fst state)core=None \/ machine_round_chosen (cfg_selected_control(memory_pipeline_order_image p)(fst state)core) index=true).
   { destruct (cfg_selected_control(memory_pipeline_order_image p)(fst state)core) as [selected|] eqn:Hselected; [right|left; reflexivity].
     destruct (memory_selected_control_oldest _ _ _ _ _ _ _ Hselected Hstep) as [other [Hother Hotherold]].
     assert (Heq:index=selected) by (eapply cfg_two_oldest_same_slot; eauto).
     subst selected; unfold machine_round_chosen; apply Nat.eqb_refl. }
   unfold memory_pipeline_prepare in Hstep.
   destruct (match cfg_selected_control(memory_pipeline_order_image p)(fst state)core with
   | None=>true | Some selected=>match nth_error (machine_round_slot_list (round_core_slots core)) selected with
     | Some (RoundActive other)=>comparison_retirement_oldest other (round_core_slots core) | _=>false end end); try discriminate.
   rewrite Hnone in Hstep.
   destruct (memory_assemble_kept_slot _ _ _ _ _ _ _ _ _ _ _ _ Hslot Hkeep Hstep) as [output [Houtput Hpublished]].
   pose proof (memory_slot_live_exact _ _ _ _ _ _ _ _ _ Houtput) as Hlive.
   destruct (machine_round_output_slot output) as [reuse|after] eqn:Hafter; [discriminate|].
   pose proof (memory_nonretiring_slot_shape _ _ _ _ _ _ _ _ Houtput Hafter) as [Hocc Hshape].
   exists after; split; [exact Hpublished|]. split; [exact Hocc|].
   destruct (round_core_task_phase task); try contradiction; try discriminate;
   rewrite Hshape; reflexivity.
Qed.


From WcetProof Require Import CfgOccurrenceOrigin CfgFreshness CfgLiveAccounting MemoryPipelineFreshness.
Theorem memory_surviving_oldest_stays_oldest p parameters state core published prepared task after :
 cfg_fresh core ->
 In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
 comparison_retirement_oldest task (round_core_slots core)=true ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 round_core_task_occurrence after=round_core_task_occurrence task ->
 comparison_retirement_oldest after (round_core_slots (machine_round_prepared_after prepared))=true.
Proof.
 intros Hfresh Hin Hold Hstep Hocc.
 destruct (memory_prepare_live_exact _ _ _ _ _ _ Hstep) as [fresh [Hfreshid Haccount]].
 unfold comparison_retirement_oldest in *; rewrite forallb_forall in *.
 intros other Hother; rewrite Hocc; apply Nat.leb_le.
 unfold branch_pending_occurrences in Hother; apply in_flat_map in Hother as [slot [Hslot Hother]].
 destruct slot as [reuse|live]; simpl in Hother; [contradiction|].
 destruct Hother as [<-|[]]. apply In_nth_error in Hslot as [index Hslot].
 assert (Hat:cfg_live_at (machine_round_prepared_after prepared) index=Some(Some(round_core_task_occurrence live))).
 { unfold cfg_live_at; rewrite nth_error_map,Hslot; reflexivity. }
 destruct (cfg_accounting_at _ _ _ _ _ _ _ Haccount Hat) as [[Hchosen Hnew]|Hprevious].
 - destruct Hfreshid as [Hnone|Hnewid]; [congruence|].
   rewrite Hnewid in Hnew; injection Hnew as Hnew; rewrite <- Hnew; simpl.
   pose proof (cfg_pending_fresh core (round_core_task_occurrence task) Hfresh (@branch_pending_active _ _ Hin)); lia.
 - apply Nat.leb_le,Hold. eapply cfg_live_at_pending; exact Hprevious.
Qed.

From Stdlib Require Import Relation_Operators.
From WcetProof Require Import AssemblyValueSemantics MemoryPipelineOperands MemoryPipelineFetch MemoryPipelineSequential MemoryPipelineRoundProgress MemoryPipelineAdmission.
(* Phase distance is independent of CFG traversal bounds. Checked value
   coverage supplies admission and supported-address obligations at each entry. *)
Theorem memory_initialized_oldest_reaches_mem program parameters model file entry zero signed unsigned memory remaining :
 memory_supported_source_image program ->
 (forall after, clos_refl_trans _ (memory_successful_step program parameters)
 ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry) after ->
 exists a outputs, memory_cfg_admitted program a=true /\ memory_cfg_gamma a (fst after) /\ memory_cfg_outputs program a=Some outputs) ->
 forall state core index task,
 clos_refl_trans _ (memory_successful_step program parameters)
 ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry) (state,core) ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 comparison_retirement_oldest task (round_core_slots core)=true ->
 machine_round_phase_rank (round_core_task_phase task)+remaining=3 ->
 exists finish final,
 clos_refl_trans _ (memory_successful_step program parameters) (state,core) finish /\
 nth_error (machine_round_slot_list (round_core_slots (snd finish))) index=Some (RoundActive final) /\
 round_core_task_occurrence final=round_core_task_occurrence task /\ round_core_task_phase final=RoundMEM.
Proof.
 intros Himage Hcoverage; induction remaining as [|remaining IH]; intros state core index task Hrun Hslot Hold Hdistance.
 - exists (state,core),task; split; [apply rt_refl|]. repeat split; auto.
   destruct (round_core_task_phase task); simpl in Hdistance; try lia; reflexivity.
 - assert (Hnonmem:round_core_task_phase task<>RoundMEM) by (intro H; rewrite H in Hdistance; simpl in Hdistance; lia).
   pose proof (memory_cursor_invariant_prefix _ _ _ _ Hrun (memory_cursor_invariant_initial _ _ _ _ _ eq_refl)) as [Hfresh [Hunique Hcursor]].
   pose proof (memory_prefix_pipeline_order _ _ _ _ Hrun (cfg_initial_pipeline_order _ _ _)) as [_ [Hordered _]].
   pose proof (memory_prefix_sources _ _ _ _ Hrun (MemoryPipelineAdmission.memory_initial_sources _ _ _ _)) as Hsources.
   assert (Hadmit:memory_pipeline_task_admitted program task).
   { unfold memory_sources in Hsources; rewrite Forall_forall in Hsources.
     exact (Hsources _ (nth_error_In _ _ Hslot)). }
   destruct (Hcoverage _ Hrun) as [a [outputs [Ha [Hg Ho]]]].
   destruct (memory_initialized_update_progress _ _ _ _ _ _ _ _ _ _ _ _ Himage Hrun Ha Hg Ho) as [next [prepared Hstep]].
   destruct (memory_oldest_nonmem_prepare_advances _ _ _ _ _ _ _ _ Hunique Hordered Hadmit Hslot Hold Hnonmem Hstep) as [advanced [Hadvanced [Hocc Hrank]]].
   assert (Hsingle:memory_successful_step program parameters (state,core) (next,machine_round_prepared_after prepared)).
   { exists prepared; split; [exact Hstep|reflexivity]. }
   assert (HrunNext:clos_refl_trans _ (memory_successful_step program parameters)
     ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry)
     (next,machine_round_prepared_after prepared)).
   { eapply rt_trans; [exact Hrun|apply rt_step; exact Hsingle]. }
   assert (HoldNext:comparison_retirement_oldest advanced (round_core_slots (machine_round_prepared_after prepared))=true).
   { eapply memory_surviving_oldest_stays_oldest; [exact Hfresh|eapply nth_error_In; exact Hslot|exact Hold|exact Hstep|exact Hocc]. }
   destruct (IH next (machine_round_prepared_after prepared) index advanced HrunNext Hadvanced HoldNext ltac:(lia)) as [finish [final [Hpath [Hfinal [Hidentity Hmem]]]]].
   exists finish,final; split.
   + eapply rt_trans; [apply rt_step; exact Hsingle|exact Hpath].
   + repeat split; auto. rewrite Hidentity,Hocc; reflexivity.
Qed.


From WcetProof Require Import Invariant MemoryPipelineProjection CfgSourceProjection.
Lemma memory_prepared_prefix_architectural_reachable p parameters before after :
 clos_refl_trans _ (memory_successful_step p parameters) before after ->
 reachable (memory_cfg_initial p) (memory_cfg_step p) tt (fst before) ->
 reachable (memory_cfg_initial p) (memory_cfg_step p) tt (fst after).
Proof.
 intro Hrun; induction Hrun; intro Hr; auto.
 - destruct H as [prepared [Hstep Hafter]].
   pose proof (memory_pipeline_prepare_commit_classification _ _ _ _ _ _ Hstep) as Hcommit.
   destruct (cfg_commits (snd x)).
   + eapply reachable_step; eauto.
   + rewrite Hcommit; exact Hr.
Qed.
Lemma memory_checked_prefix_value_coverage p parameters evidence before after :
 check_invariant (memory_cfg_ops p) tt evidence=true ->
 memory_cfg_gamma (memory_cfg_entry p) (fst before) ->
 clos_refl_trans _ (memory_successful_step p parameters) before after ->
 exists a outputs, memory_cfg_admitted p a=true /\ memory_cfg_gamma a (fst after) /\
 memory_cfg_outputs p a=Some outputs.
Proof.
 intros Hcheck Hinitial Hrun.
 assert (Hr:reachable (memory_cfg_initial p) (memory_cfg_step p) tt (fst after)).
 { eapply memory_prepared_prefix_architectural_reachable; [exact Hrun|apply reachable_initial;exact Hinitial]. }
 destruct (memory_cfg_invariant_sound _ _ Hcheck _ Hr) as [i [a [Hget Hg]]].
 pose proof (@check_invariant_row unit memory_cfg_annotation (memory_cfg_ops p) tt evidence i Hcheck
 (@bounded_annotation_some memory_cfg_annotation evidence i a Hget)) as Hrow.
 unfold check_annotation in Hrow; rewrite Hget in Hrow.
 destruct (coverage_at evidence i); try discriminate.
 apply andb_true_iff in Hrow as [Had Hrow].
 cbn in Hrow; destruct (memory_cfg_outputs p a) as [outputs|] eqn:Ho; try discriminate.
 exists a,outputs; auto.
Qed.

Corollary memory_checked_oldest_eventually_mem p parameters model file entry zero signed unsigned memory evidence state core index task :
 memory_supported_source_image p ->
 check_invariant (memory_cfg_ops p) tt evidence=true ->
 memory_cfg_gamma (memory_cfg_entry p) (OrderState (LoopState entry file zero) signed unsigned,memory) ->
 clos_refl_trans _ (memory_successful_step p parameters)
 ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry) (state,core) ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 comparison_retirement_oldest task (round_core_slots core)=true ->
 exists finish final,
 clos_refl_trans _ (memory_successful_step p parameters) (state,core) finish /\
 nth_error (machine_round_slot_list (round_core_slots (snd finish))) index=Some (RoundActive final) /\
 round_core_task_occurrence final=round_core_task_occurrence task /\ round_core_task_phase final=RoundMEM.
Proof.
 intros Himage Hcheck Hinitial Hrun Hslot Hold.
 eapply (memory_initialized_oldest_reaches_mem p parameters model file entry zero signed unsigned memory
 (3-machine_round_phase_rank (round_core_task_phase task)) Himage).
 - intros after Hprefix; eapply memory_checked_prefix_value_coverage; [exact Hcheck| |exact Hprefix]; exact Hinitial.
 - exact Hrun.
 - exact Hslot.
 - exact Hold.
 - destruct (round_core_task_phase task); reflexivity.
Qed.
