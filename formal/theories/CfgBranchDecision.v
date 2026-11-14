(* SPDX-License-Identifier: BSD-3-Clause
   Branch targets remain tied to architectural flags across integrated rounds.
   Identity coherence and freshness are structural invariants, not schedules. *)
From Stdlib Require Import List Bool Arith ZArith Lia Relation_Operators.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore MachineComparisonCommit BranchControlEffects BranchFlagDependencies
 CollectingBranchBoundary ComparisonRound CfgRound CfgCollectingSound CfgOperandProtection
 CfgResourceSeparation CfgFreshness CfgOccurrenceOrigin.
Import ListNotations.
Lemma cfg_retirement_is_oldest program model state core index next retired task :
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 cfg_retirement program model state core index=Some (next,retired) ->
 comparison_retirement_oldest task (round_core_slots core)=true.
Proof.
 intros Hslot. unfold cfg_retirement; rewrite Hslot.
 destruct (machine_round_phase_eqb (round_core_task_phase task) RoundMEM &&
 comparison_retirement_oldest task (round_core_slots core) &&
 Z.eqb (order_pc state) (occurrence_address (round_core_task_occurrence task))) eqn:Hg; try discriminate.
 intros _. apply andb_true_iff in Hg as [Hg _]. now apply andb_true_iff in Hg as [_ Hg].
Qed.
Lemma cfg_retirement_preserves_branch_flags program model state core index next retired occurrence :
 cfg_identity_coherent core ->
 In occurrence (branch_pending_occurrences (round_core_slots core)) ->
 branch_supported program (occurrence_address occurrence)=true ->
 branch_machine_flags_clear program (occurrence_number occurrence) (round_core_slots core)=true ->
 cfg_retirement program model state core index=Some (next,retired) ->
 order_flags state=order_flags next.
Proof.
 intros Hid Hin Hbranch Hclear Hr.
 destruct (cfg_retirement_source program model state core index next retired Hr) as [task [Hslot [Hmem Hpc]]].
 pose proof (cfg_retirement_is_oldest program model state core index next retired task Hslot Hr) as Hold.
 assert (Htask:In (round_core_task_occurrence task) (branch_pending_occurrences (round_core_slots core))).
 { apply branch_pending_active. eapply nth_error_In; exact Hslot. }
 unfold comparison_retirement_oldest in Hold. apply forallb_forall with (x:=occurrence) in Hold; auto.
 apply Nat.leb_le in Hold.
 destruct (Nat.eq_dec (occurrence_number (round_core_task_occurrence task)) (occurrence_number occurrence)) as [Heq|Hneq].
 - pose proof (Hid _ _ Htask Hin Heq) as Haddress.
   unfold branch_supported in Hbranch. destruct (program (occurrence_address occurrence)) as [[base|condition target]|] eqn:Hlookup; try discriminate.
   eapply order_nonwriter_preserves_flags with (instruction:=OrderBranch condition target); [|reflexivity|eapply cfg_retirement_architectural; exact Hr].
   rewrite Hpc,Haddress; exact Hlookup.
 - eapply branch_flags_clear_retirement; eauto using cfg_retirement_architectural; lia.
Qed.
Theorem cfg_prepare_preserves_branch_flags program parameters state core published prepared occurrence :
 cfg_identity_coherent core ->
 In occurrence (branch_pending_occurrences (round_core_slots core)) ->
 branch_supported program (occurrence_address occurrence)=true ->
 branch_machine_flags_clear program (occurrence_number occurrence) (round_core_slots core)=true ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 order_flags state=order_flags published.
Proof.
 intros Hid Hin Hbranch Hclear. unfold cfg_prepare.
 destruct (match cfg_selected_control program state core with None=>true | Some index=>
 match nth_error (machine_round_slot_list (round_core_slots core)) index with
 | Some (RoundActive task)=>comparison_retirement_oldest task (round_core_slots core)
 | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[next retired]|] eqn:Hr; try discriminate.
   intro H. pose proof (@cfg_assemble_architecture program _ state core next (Some index) (Some retired) _ published prepared H) as ->.
   eapply cfg_retirement_preserves_branch_flags; eauto.
 - intro H. pose proof (@cfg_assemble_architecture program _ state core state None None _ published prepared H) as ->. reflexivity.
Qed.
Definition cfg_branch_decisions program state core := forall task,
 In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
 (round_core_task_phase task=RoundEX \/ round_core_task_phase task=RoundMEM) ->
 cfg_is_branch program task=true ->
 exists target, round_core_task_results task=[(R15,target)] /\
 branch_target_observation program (round_core_task_occurrence task) state=Some target /\
 branch_machine_flags_clear program (occurrence_number (round_core_task_occurrence task)) (round_core_slots core)=true.
Lemma cfg_branch_decode_observation program occurrence state captured next :
 branch_decode_effect program occurrence state=Some (captured,next) ->
 branch_target_observation program occurrence state=Some (order_pc next).
Proof.
 intro H. destruct (branch_decode_effect_sound program occurrence state H) as [Hcapture [_ [Hnext _]]].
 unfold branch_target_observation. rewrite <- Hcapture. unfold order_step in Hnext; rewrite Hnext; reflexivity.
Qed.
Lemma cfg_slot_branch_decision program model state core retiring retired index slot output after :
 cfg_branch_decisions program state core ->
 In slot (machine_round_slot_list (round_core_slots core)) ->
 cfg_slot program model state core retiring retired index slot=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after ->
 (round_core_task_phase after=RoundEX \/ round_core_task_phase after=RoundMEM) ->
 cfg_is_branch program after=true ->
 In (round_core_task_occurrence after) (branch_pending_occurrences (round_core_slots core)) /\
 exists target, round_core_task_results after=[(R15,target)] /\
 branch_target_observation program (round_core_task_occurrence after) state=Some target /\
 branch_machine_flags_clear program (occurrence_number (round_core_task_occurrence after)) (round_core_slots core)=true.
Proof.
 intros Hdecisions Hin Hstep Ho Hlate Hbranch.
 destruct (cfg_slot_active_shape program model state core retiring retired index slot output after Hstep Ho)
 as [before [Hslot [Hocc _]]]. subst slot.
 split; [rewrite Hocc; apply branch_pending_active; exact Hin|].
 assert (Hb:cfg_is_branch program before=true) by (unfold cfg_is_branch in *; now rewrite Hocc in Hbranch).
 unfold cfg_slot in Hstep. destruct (machine_round_chosen retiring index); [inversion Hstep; subst; discriminate|].
 rewrite Hb in Hstep. unfold cfg_branch_stage in Hstep.
 destruct (round_core_task_phase before) eqn:Hphase.
 - inversion Hstep; subst output; simpl in Ho; inversion Ho; subst after. destruct Hlate; discriminate.
 - destruct (machine_round_chosen (machine_round_decode_index (round_core_slots core)) index &&
   branch_machine_flags_clear program (occurrence_number (round_core_task_occurrence before)) (round_core_slots core)) eqn:Hguard.
   + destruct (branch_decode_effect program (round_core_task_occurrence before) state) as [[captured next]|] eqn:Heffect; try discriminate.
     inversion Hstep; subst output; simpl in Ho; inversion Ho; subst after.
     exists (order_pc next); split; [reflexivity|]. split.
     * eapply cfg_branch_decode_observation; exact Heffect.
     * apply andb_true_iff in Hguard as [_ Hclear]; exact Hclear.
   + inversion Hstep; subst output; simpl in Ho; inversion Ho; subst after. destruct Hlate; congruence.
 - inversion Hstep; subst output; simpl in Ho; inversion Ho; subst after.
   exact (Hdecisions before Hin (or_introl Hphase) Hb).
 - discriminate.
Qed.
Definition cfg_branch_slot_valid program state core slot := match slot with
 | RoundReusable _=>True
 | RoundActive task=>
 (round_core_task_phase task=RoundEX \/ round_core_task_phase task=RoundMEM) -> cfg_is_branch program task=true ->
 exists target, round_core_task_results task=[(R15,target)] /\
 branch_target_observation program (round_core_task_occurrence task) state=Some target /\
 branch_machine_flags_clear program (occurrence_number (round_core_task_occurrence task)) (round_core_slots core)=true end.
Lemma cfg_issue_branch_valid program model core issue state after :
 comparison_round_issue program model core=RoundCoreSuccess issue ->
 cfg_branch_slot_valid program state after (machine_round_issue_slot issue).
Proof.
 unfold comparison_round_issue.
 destruct (program (round_core_fetch_pc core)); [|intro H; inversion H; exact I].
 destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))); try discriminate.
 destruct (comparison_round_fetch_supported o); try discriminate.
 destruct (CacheLRU.cache_hit (round_core_cache core) (round_core_fetch_pc core));
 intro H; inversion H; intros [Hex|Hmem]; discriminate.
Qed.
Lemma cfg_transfer_branch_slot program parameters state core published prepared retiring retired index slot output :
 cfg_fresh core -> cfg_identity_coherent core -> cfg_branch_decisions program state core ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 In slot (machine_round_slot_list (round_core_slots core)) ->
 cfg_slot program (comparison_round_model program parameters) state core retiring retired index slot=RoundCoreSuccess output ->
 cfg_branch_slot_valid program published (machine_round_prepared_after prepared) (machine_round_output_slot output).
Proof.
 intros Hfresh Hid Hdecisions Hstep Hin Hslot.
 destruct (machine_round_output_slot output) as [reuse|after] eqn:Ho; [exact I|].
 intros Hlate Hbranch.
 destruct (cfg_slot_branch_decision program _ state core retiring retired index slot output after Hdecisions Hin Hslot Ho Hlate Hbranch)
 as [Hpending [target [Hresults [Htarget Hclear]]]].
 exists target; split; [exact Hresults|]. split.
 - rewrite <- Htarget. symmetry. apply branch_target_only_flags; [exact Hbranch|].
   eapply cfg_prepare_preserves_branch_flags; eauto.
 - eapply cfg_prepare_preserves_branch_gate; eauto using cfg_pending_fresh.
Qed.
Theorem cfg_prepare_preserves_branch_decisions program parameters state core published prepared :
 cfg_fresh core -> cfg_identity_coherent core -> cfg_branch_decisions program state core ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_branch_decisions program published (machine_round_prepared_after prepared).
Proof.
 intros Hfresh Hid Hdecisions Hfull.
 assert (Hslots:Forall (cfg_branch_slot_valid program published (machine_round_prepared_after prepared))
 (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared)))).
 { pose proof Hfull as Hassemble. unfold cfg_prepare in Hassemble.
   destruct (match cfg_selected_control program state core with None=>true | Some index=>
   match nth_error (machine_round_slot_list (round_core_slots core)) index with
   | Some (RoundActive task)=>comparison_retirement_oldest task (round_core_slots core)
   | _=>false end end); try discriminate.
   destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
   - destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[next retired]|] eqn:Hr; try discriminate.
     eapply cfg_assemble_slot_property; [exact I|intros; eapply cfg_issue_branch_valid; eauto| |exact Hassemble].
     intros; eapply cfg_transfer_branch_slot; eauto.
   - eapply cfg_assemble_slot_property; [exact I|intros; eapply cfg_issue_branch_valid; eauto| |exact Hassemble].
     intros; eapply cfg_transfer_branch_slot; eauto. }
 intros task Hin. rewrite Forall_forall in Hslots. exact (Hslots _ Hin).
Qed.
Definition cfg_branch_invariant program (s:order_state * machine_round_core) :=
 cfg_fresh (snd s) /\ cfg_identity_coherent (snd s) /\ cfg_branch_decisions program (fst s) (snd s).
Theorem cfg_step_preserves_branch_invariant program parameters before after :
 cfg_branch_invariant program before -> cfg_successful_step program parameters before after ->
 cfg_branch_invariant program after.
Proof.
 intros [Hfresh [Hid Hdecisions]] [prepared [Hstep Hafter]]. unfold cfg_branch_invariant; rewrite Hafter.
 split; [eapply cfg_prepare_preserves_freshness; eauto|]. split.
 - eapply cfg_prepare_preserves_identity; eauto.
 - eapply cfg_prepare_preserves_branch_decisions; eauto.
Qed.
Theorem cfg_prefix_branch_invariant program parameters before after :
 clos_refl_trans _ (cfg_successful_step program parameters) before after ->
 cfg_branch_invariant program before -> cfg_branch_invariant program after.
Proof.
 intro Hrun; induction Hrun.
 - intro Hinv; eapply cfg_step_preserves_branch_invariant; eauto.
 - auto.
 - auto.
Qed.
Theorem cfg_initialized_branch_invariant program model file entry zero signed unsigned :
 cfg_branch_invariant program
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry).
Proof.
 split; [apply cfg_initial_freshness|]. split; [apply cfg_initial_identity|].
 intros task Hin; simpl in Hin; intuition discriminate.
Qed.
Lemma cfg_branch_capture_current occurrence state :
 order_pc state=occurrence_address occurrence -> branch_capture occurrence state=state.
Proof. destruct state as [[pc registers zero] signed unsigned]; intro H; change (pc=occurrence_address occurrence) in H; subst pc; reflexivity. Qed.
Theorem cfg_branch_retirement_progress program model state core index task :
 cfg_branch_decisions program state core ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM -> cfg_is_branch program task=true ->
 comparison_retirement_oldest task (round_core_slots core)=true ->
 order_pc state=occurrence_address (round_core_task_occurrence task) ->
 exists next retired, cfg_retirement program model state core index=Some (next,retired).
Proof.
 intros Hdecisions Hslot Hphase Hbranch Hold Hpc.
 assert (Hin:In (RoundActive task) (machine_round_slot_list (round_core_slots core))) by (eapply nth_error_In; exact Hslot).
 destruct (Hdecisions task Hin (or_intror Hphase) Hbranch) as [target [Hresults [Htarget Hclear]]].
 unfold branch_target_observation in Htarget. rewrite (cfg_branch_capture_current _ _ Hpc) in Htarget.
 destruct (order_next program state) as [next|] eqn:Hnext; try discriminate.
 inversion Htarget as [Htargetpc].
 unfold cfg_is_branch,branch_supported in Hbranch.
 destruct (program (occurrence_address (round_core_task_occurrence task))) as [[base|condition destination]|] eqn:Hlookup; try discriminate.
 unfold cfg_retirement; rewrite Hslot,Hphase,Hold,Hpc,Z.eqb_refl; simpl.
 rewrite Hlookup. rewrite Hnext,Hresults. rewrite Htargetpc,Z.eqb_refl. eauto.
Qed.
