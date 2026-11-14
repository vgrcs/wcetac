(* SPDX-License-Identifier: BSD-3-Clause
   Unique physical ownership of live occurrences. No ghost scheduling input. *)
From Stdlib Require Import List Bool Arith Lia Relation_Operators.
From WcetProof Require Import RegisterIdentity MachineRoundCore CfgRound CfgFreshness
 CfgLiveAccounting CfgOccurrenceOrigin CfgBranchDecision MachineComparisonCommit.
Import ListNotations.
Definition cfg_live_at core index := nth_error
 (map cfg_live_occurrence (machine_round_slot_list (round_core_slots core))) index.
Definition cfg_live_unique core := forall i j first second,
 cfg_live_at core i=Some (Some first) -> cfg_live_at core j=Some (Some second) ->
 occurrence_number first=occurrence_number second -> i=j.
Lemma cfg_live_at_pending core index occurrence :
 cfg_live_at core index=Some (Some occurrence) ->
 In occurrence (BranchFlagDependencies.branch_pending_occurrences (round_core_slots core)).
Proof.
 unfold cfg_live_at. rewrite nth_error_map.
 destruct (nth_error (machine_round_slot_list (round_core_slots core)) index) as [[reuse|task]|] eqn:Hs; try discriminate.
 intro H; inversion H; subst. apply BranchFlagDependencies.branch_pending_active.
 eapply nth_error_In; exact Hs.
Qed.
Lemma cfg_accounting_at core after selected retiring fresh index occurrence :
 cfg_live_accounting core selected retiring fresh after ->
 cfg_live_at after index=Some (Some occurrence) ->
 (machine_round_chosen (machine_round_reuse_index (round_core_slots core)) index=true /\ fresh=Some occurrence) \/
 cfg_live_at core index=Some (Some occurrence).
Proof.
 unfold cfg_live_accounting,cfg_live_at. intros Haccount Hafter. rewrite Haccount in Hafter.
 destruct (round_core_slots core) as [a b c].
 destruct index as [|[|[|index]]]; simpl in Hafter |- *; try (destruct index; discriminate).
 all: unfold cfg_live_after in Hafter.
 all: repeat match goal with Hafter : context [if ?b then _ else _] |- _ => destruct b eqn:?; try discriminate end.
 all: try (left; split; [assumption || reflexivity|injection Hafter; auto]).
 all: right; exact Hafter.
Qed.
Theorem cfg_prepare_preserves_live_uniqueness program parameters state core published prepared :
 cfg_fresh core -> cfg_live_unique core ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_live_unique (machine_round_prepared_after prepared).
Proof.
 intros Hfresh Hunique Hstep i j first second Hi Hj Heq.
 destruct (cfg_prepare_live_exact program parameters state core published prepared Hstep) as [fresh [Hfreshid Haccount]].
 destruct (cfg_accounting_at _ _ _ _ _ _ _ Haccount Hi) as [[HchosenI Hfi]|HoldI];
 destruct (cfg_accounting_at _ _ _ _ _ _ _ Haccount Hj) as [[HchosenJ Hfj]|HoldJ].
 - destruct (machine_round_reuse_index (round_core_slots core)); simpl in *; try discriminate.
   apply Nat.eqb_eq in HchosenI,HchosenJ; congruence.
 - destruct Hfreshid as [Hnone|Hnew]; [congruence|].
   rewrite Hnew in Hfi; injection Hfi as Hfi; subst first.
   pose proof (cfg_pending_fresh core second Hfresh (cfg_live_at_pending _ _ _ HoldJ)); simpl in Heq; lia.
 - destruct Hfreshid as [Hnone|Hnew]; [congruence|].
   rewrite Hnew in Hfj; injection Hfj as Hfj; subst second.
   pose proof (cfg_pending_fresh core first Hfresh (cfg_live_at_pending _ _ _ HoldI)); simpl in Heq; lia.
 - eapply Hunique; eauto.
Qed.
Theorem cfg_initial_live_unique model file entry : cfg_live_unique (machine_round_initial model file entry).
Proof.
 intros i j first second Hi. unfold cfg_live_at in Hi; simpl in Hi.
 destruct i as [|[|[|i]]]; simpl in Hi; try discriminate; destruct i; discriminate.
Qed.
Theorem cfg_prefix_live_unique program parameters before after :
 clos_refl_trans _ (cfg_successful_step program parameters) before after ->
 cfg_fresh (snd before) /\ cfg_live_unique (snd before) ->
 cfg_fresh (snd after) /\ cfg_live_unique (snd after).
Proof.
 intro Hrun; induction Hrun.
 - intros [Hfresh Hunique]. destruct H as [prepared [Hstep Hafter]]. rewrite Hafter.
   split; [eapply cfg_prepare_preserves_freshness|eapply cfg_prepare_preserves_live_uniqueness]; eauto.
 - auto.
 - auto.
Qed.
Lemma cfg_live_at_active core index task :
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 cfg_live_at core index=Some (Some (round_core_task_occurrence task)).
Proof. intro H; unfold cfg_live_at; rewrite nth_error_map,H; reflexivity. Qed.
Theorem cfg_oldest_strictly_before_others core index task other_index other :
 cfg_live_unique core ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 comparison_retirement_oldest task (round_core_slots core)=true ->
 cfg_live_at core other_index=Some (Some other) -> index<>other_index ->
 occurrence_number (round_core_task_occurrence task)<occurrence_number other.
Proof.
 intros Hunique Hslot Hold Hother Hneq.
 unfold comparison_retirement_oldest in Hold. rewrite forallb_forall in Hold.
 specialize (Hold other (cfg_live_at_pending _ _ _ Hother)). apply Nat.leb_le in Hold.
 assert (occurrence_number (round_core_task_occurrence task)<>occurrence_number other).
 { intro Heq; apply Hneq. eapply Hunique; [apply cfg_live_at_active; exact Hslot|exact Hother|exact Heq]. }
 lia.
Qed.
Theorem cfg_retirement_removes_strict_oldest program model state core index next retired task other_index other :
 cfg_live_unique core ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 cfg_retirement program model state core index=Some (next,retired) ->
 cfg_live_at core other_index=Some (Some other) -> index<>other_index ->
 occurrence_number (round_core_task_occurrence task)<occurrence_number other.
Proof.
 intros Hunique Hslot Hretire Hother Hneq.
 eapply cfg_oldest_strictly_before_others; eauto. eapply cfg_retirement_is_oldest; eauto.
Qed.
Theorem cfg_selected_control_oldest program parameters state core published prepared index :
 cfg_selected_control program state core=Some index ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 exists task, nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) /\
 comparison_retirement_oldest task (round_core_slots core)=true.
Proof.
 intros Hselected. unfold cfg_prepare; rewrite Hselected.
 destruct (nth_error (machine_round_slot_list (round_core_slots core)) index) as [[reuse|task]|] eqn:Hslot; try discriminate.
 destruct (comparison_retirement_oldest task (round_core_slots core)) eqn:Hold; try discriminate.
 intros _; exists task; auto.
Qed.
Theorem cfg_control_flush_only_younger program parameters state core published prepared index other_index other :
 cfg_live_unique core -> cfg_selected_control program state core=Some index ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_live_at core other_index=Some (Some other) -> index<>other_index ->
 exists task, nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) /\
 occurrence_number (round_core_task_occurrence task)<occurrence_number other.
Proof.
 intros Hunique Hselected Hstep Hother Hneq.
 destruct (cfg_selected_control_oldest _ _ _ _ _ _ _ Hselected Hstep) as [task [Hslot Hold]].
 exists task; split; [exact Hslot|]. eapply cfg_oldest_strictly_before_others; eauto.
Qed.

(* The previous per-phase serial result now gives unique physical occupancy. *)
From WcetProof Require Import CfgPipelineOrder.
Theorem cfg_phase_unique_slot core phase i j first second :
 cfg_live_unique core -> cfg_phase_serial_unique phase core ->
 nth_error (machine_round_slot_list (round_core_slots core)) i=Some (RoundActive first) ->
 nth_error (machine_round_slot_list (round_core_slots core)) j=Some (RoundActive second) ->
 round_core_task_phase first=phase -> round_core_task_phase second=phase -> i=j.
Proof.
 intros Hunique Hphase Hi Hj Hfirst Hsecond.
 eapply Hunique; [apply cfg_live_at_active; exact Hi|apply cfg_live_at_active; exact Hj|].
 apply Hphase; auto; eapply nth_error_In; eassumption.
Qed.
Theorem cfg_two_oldest_same_slot core i j first second :
 cfg_live_unique core ->
 nth_error (machine_round_slot_list (round_core_slots core)) i=Some (RoundActive first) ->
 nth_error (machine_round_slot_list (round_core_slots core)) j=Some (RoundActive second) ->
 comparison_retirement_oldest first (round_core_slots core)=true ->
 comparison_retirement_oldest second (round_core_slots core)=true -> i=j.
Proof.
 intros Hu Hi Hj Hfirst Hsecond. destruct (Nat.eq_dec i j); auto.
 pose proof (cfg_oldest_strictly_before_others core i first j _ Hu Hi Hfirst
 (cfg_live_at_active _ _ _ Hj) n).
 assert (j<>i) by congruence.
 pose proof (cfg_oldest_strictly_before_others core j second i _ Hu Hj Hsecond
 (cfg_live_at_active _ _ _ Hi) H0). lia.
Qed.
Theorem cfg_selected_retirement_same_slot program parameters state core published prepared selected retiring :
 cfg_live_unique core -> cfg_selected_control program state core=Some selected ->
 machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0=Some retiring ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) -> selected=retiring.
Proof.
 intros Hunique Hselected Hretiring Hstep.
 destruct (cfg_selected_control_oldest _ _ _ _ _ _ _ Hselected Hstep) as [first [Hfirst Holdfirst]].
 unfold cfg_prepare in Hstep. rewrite Hselected,Hfirst,Holdfirst,Hretiring in Hstep.
 destruct (cfg_retirement program (ComparisonRound.comparison_round_model program parameters) state core retiring)
 as [[next retired]|] eqn:Hr; try discriminate.
 destruct (CfgOperandProtection.cfg_retirement_source _ _ _ _ _ _ _ Hr) as [second [Hsecond _]].
 eapply cfg_two_oldest_same_slot; eauto. eapply cfg_retirement_is_oldest; eauto.
Qed.
