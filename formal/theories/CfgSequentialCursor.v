(* SPDX-License-Identifier: BSD-3-Clause
   Ordinary update accounting for the physical cursor relation. *)
From Stdlib Require Import List Bool Arith Lia ZArith Sorting.Permutation Sorting.Sorted.
From WcetProof Require Import RegisterIdentity MachineRoundCore AssemblyOrderSemantics ComparisonRound CfgRound
 CfgCursorPath BranchFlagDependencies CfgMachineCursor CfgLiveAccounting CfgFreshness CfgOccurrenceOrigin.
Import ListNotations.
Local Open Scope nat_scope.
Definition cfg_occurrence_list (o:option instruction_occurrence) := match o with None=>[] | Some x=>[x] end.
Definition cfg_removed_occurrences core retiring := match retiring with
 | None=>[] | Some index=>match nth_error (machine_round_slot_list (round_core_slots core)) index with
   | Some slot=>cfg_occurrence_list (cfg_live_occurrence slot) | None=>[] end end.
Lemma cfg_pending_as_options slots :
 branch_pending_occurrences slots = flat_map cfg_occurrence_list
 (map cfg_live_occurrence (machine_round_slot_list slots)).
Proof. destruct slots as [a b c]; destruct a,b,c; reflexivity. Qed.

Ltac cfg_move_head a prefix suffix :=
 lazymatch suffix with
 | a :: ?tail => apply (@Permutation_cons_app instruction_occurrence _ prefix tail a); cbn [app]
 | ?b :: ?tail => let prefix2 := eval cbn [app] in (prefix++[b]) in cfg_move_head a prefix2 tail
 end.
Ltac cfg_small_permutation :=
 first [apply Permutation_refl |
 lazymatch goal with |- Permutation (?a::?tail) ?rhs =>
 cfg_move_head a (@nil instruction_occurrence) rhs; cfg_small_permutation end].

Theorem cfg_unselected_live_balance core after retiring fresh :
 cfg_live_accounting core None retiring fresh after ->
 (machine_round_reuse_index (round_core_slots core)=None -> fresh=None) ->
 Permutation (branch_pending_occurrences (round_core_slots core)++cfg_occurrence_list fresh)
 (cfg_removed_occurrences core retiring++branch_pending_occurrences (round_core_slots after)).
Proof.
 intros Haccount Hnone. rewrite (cfg_pending_as_options (round_core_slots after)).
 unfold cfg_live_accounting in Haccount; rewrite Haccount.
 unfold cfg_removed_occurrences.
 destruct (round_core_slots core) as [a b c].
 destruct a as [[|]|a],b as [[|]|b],c as [[|]|c];
 cbn [machine_round_reuse_index machine_round_find_slot machine_round_slot_list
 round_core_slot0 round_core_slot1 round_core_slot2 machine_round_is_old_done] in Hnone |- *;
 try (specialize (Hnone eq_refl); subst fresh).
 all: destruct retiring as [index|]; [destruct index as [|[|[|index]]]|];
 try (destruct index); try (try (destruct fresh as [fresh|]));
 cbn [cfg_live_after cfg_removed_occurrences machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2
 machine_round_chosen nth_error cfg_live_occurrence cfg_occurrence_list flat_map map app branch_pending_occurrences];
 simpl; cfg_small_permutation.
Qed.
Definition cfg_fresh_cursor_effect core after fresh :=
 (fresh=None /\ round_core_fetch_pc after=round_core_fetch_pc core) \/
 (fresh=Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)) /\
 round_core_fetch_pc after=(round_core_fetch_pc core+4)%Z).
Theorem cfg_assemble_sequential_balance program model state core next retiring retired published prepared :
 cfg_assemble program model state core next retiring retired None=RoundCoreSuccess (published,prepared) ->
 exists fresh,
 cfg_fresh_cursor_effect core (machine_round_prepared_after prepared) fresh /\
 Permutation (branch_pending_occurrences (round_core_slots core)++cfg_occurrence_list fresh)
 (cfg_removed_occurrences core retiring++branch_pending_occurrences (round_core_slots (machine_round_prepared_after prepared))).
Proof.
 unfold cfg_assemble.
 destruct (match machine_round_reuse_index (round_core_slots core) with
 | Some _=>comparison_round_issue program model core
 | None=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end) as [issue|reason] eqn:Hi; try discriminate.
 destruct (cfg_slot program model state core retiring retired 0 (round_core_slot0 (round_core_slots core))) as [a|reason] eqn:Ha; try discriminate.
 destruct (cfg_slot program model state core retiring retired 1 (round_core_slot1 (round_core_slots core))) as [b|reason] eqn:Hb; try discriminate.
 destruct (cfg_slot program model state core retiring retired 2 (round_core_slot2 (round_core_slots core))) as [c|reason] eqn:Hc; try discriminate.
 intro H; inversion H; subst.
 exists (cfg_live_occurrence (machine_round_issue_slot issue)); split.
 - unfold cfg_fresh_cursor_effect; cbn [cfg_control_finish machine_round_publish_preparation machine_round_prepared_after round_core_fetch_pc].
   destruct (machine_round_reuse_index (round_core_slots core)); [|inversion Hi; left; auto].
   unfold comparison_round_issue in Hi.
   destruct (program (round_core_fetch_pc core)); [|inversion Hi; left; auto].
   destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))) eqn:Hpc; try discriminate.
   assert (Hw:word=(round_core_fetch_pc core+4)%Z).
   { unfold occurrence_pc in Hpc; simpl in Hpc.
     destruct ((0 <=? round_core_fetch_pc core)%Z && (round_core_fetch_pc core <=? 4294967291)%Z &&
       (round_core_fetch_pc core mod 4 =? 0)%Z); inversion Hpc; reflexivity. }
   destruct (comparison_round_fetch_supported o); try discriminate.
   inversion Hi; right; split; [reflexivity|exact Hw].
 - apply cfg_unselected_live_balance.
   + unfold cfg_live_accounting. cbn [cfg_control_finish machine_round_publish_preparation machine_round_prepared_after round_core_slots
     machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2 map].
     apply cfg_slot_live_exact in Ha; apply cfg_slot_live_exact in Hb; apply cfg_slot_live_exact in Hc.
     unfold cfg_live_after.
     repeat match goal with |- context [if ?b then _ else _] => destruct b end;
     rewrite ?Ha,?Hb,?Hc; reflexivity.
   + intro Hnone; rewrite Hnone in Hi; inversion Hi; reflexivity.
Qed.

Lemma cfg_sorted_fresh_append core queue fresh :
 cfg_fresh core -> Permutation (branch_pending_occurrences (round_core_slots core)) queue ->
 StronglySorted cfg_issue_before queue ->
 fresh=InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core) ->
 StronglySorted cfg_issue_before (queue++[fresh]).
Proof.
 intros Hfresh Hperm Hsorted ->.
 assert (Hall:Forall (fun x=>occurrence_number x<round_core_next_issue core) queue).
 { apply Forall_forall; intros x Hin. eapply cfg_pending_fresh; [exact Hfresh|].
   eapply Permutation_in; [apply Permutation_sym; exact Hperm|exact Hin]. }
 clear Hperm Hfresh. induction Hsorted; simpl; [repeat constructor|].
 inversion Hall; subst. constructor; [apply IHHsorted; assumption|].
 apply Forall_app; split; [assumption|]. constructor; [assumption|constructor].
Qed.
Theorem cfg_assemble_no_retirement_cursor program model state core published prepared :
 cfg_fresh core -> cfg_machine_cursor program state core ->
 cfg_assemble program model state core state None None None=RoundCoreSuccess (published,prepared) ->
 cfg_machine_cursor program published (machine_round_prepared_after prepared).
Proof.
 intros Hfresh [queue [Hperm [Hsorted Hcursor]]] Hstep.
 pose proof (@cfg_assemble_architecture _ _ _ _ _ _ _ _ _ _ Hstep) as E; subst published.
 destruct (cfg_assemble_sequential_balance _ _ _ _ _ _ _ _ _ Hstep) as [fresh [Heffect Hbalance]].
 cbn [cfg_removed_occurrences app] in Hbalance.
 destruct Heffect as [[-> Hpc]|[-> Hpc]].
 - rewrite app_nil_r in Hbalance. exists queue; rewrite Hpc; split; [|auto].
   eapply Permutation_trans; [apply Permutation_sym; exact Hbalance|exact Hperm].
 - exists (queue++[InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)]).
   split.
   + eapply Permutation_trans; [apply Permutation_sym; exact Hbalance|]. apply Permutation_app_tail; exact Hperm.
   + split; [eapply cfg_sorted_fresh_append; eauto|]. rewrite Hpc; apply cfg_cursor_fetch_append; auto.
Qed.
Lemma cfg_find_none predicate slots start :
 machine_round_find_slot predicate slots start=None ->
 forall slot, In slot slots -> predicate slot=false.
Proof.
 revert start; induction slots as [|head tail IH]; intros start H slot Hin; [contradiction|].
 simpl in H. destruct (predicate head) eqn:Hp; try discriminate.
 destruct Hin as [<-|Hin]; [exact Hp|eapply IH; eauto].
Qed.
Lemma cfg_no_control_nonbranch program state core task :
 cfg_selected_control program state core=None ->
 In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
 occurrence_address (round_core_task_occurrence task)=order_pc state ->
 CollectingBranchBoundary.branch_supported program (order_pc state)=false.
Proof.
 unfold cfg_selected_control. intros Hnone Hin Hpc.
 pose proof (cfg_find_none _ _ _ Hnone _ Hin) as H.
 cbn in H; unfold cfg_is_branch in H; rewrite Hpc,Z.eqb_refl,andb_true_r in H; exact H.
Qed.
Lemma cfg_oldest_queue_head core queue task :
 Permutation (branch_pending_occurrences (round_core_slots core)) queue ->
 StronglySorted cfg_issue_before queue ->
 In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
 MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)=true ->
 exists rest, queue=round_core_task_occurrence task::rest.
Proof.
 intros Hperm Hsorted Hin Hold. apply cfg_sorted_minimum_head; auto.
 - eapply Permutation_in; [exact Hperm|apply branch_pending_active; exact Hin].
 - intros other Hother. unfold MachineComparisonCommit.comparison_retirement_oldest in Hold.
   rewrite forallb_forall in Hold; apply Nat.leb_le,Hold.
   eapply Permutation_in; [apply Permutation_sym; exact Hperm|exact Hother].
Qed.
Theorem cfg_assemble_retirement_cursor program parameters state core next index retired published prepared :
 cfg_fresh core -> cfg_machine_cursor program state core ->
 cfg_selected_control program state core=None ->
 cfg_retirement program (comparison_round_model program parameters) state core index=Some (next,retired) ->
 cfg_assemble program (comparison_round_model program parameters) state core next (Some index) (Some retired) None=
 RoundCoreSuccess (published,prepared) ->
 cfg_machine_cursor program published (machine_round_prepared_after prepared).
Proof.
 intros Hfresh [queue [Hperm [Hsorted Hcursor]]] Hselected Hretire Hstep.
 pose proof (@cfg_assemble_architecture _ _ _ _ _ _ _ _ _ _ Hstep) as E; subst published.
 destruct (CfgOperandProtection.cfg_retirement_source _ _ _ _ _ _ _ Hretire) as [task [Hslot [Hphase Hpc]]].
 assert (Hin:In (RoundActive task) (machine_round_slot_list (round_core_slots core))) by (eapply nth_error_In; exact Hslot).
 pose proof (CfgBranchDecision.cfg_retirement_is_oldest _ _ _ _ _ _ _ _ Hslot Hretire) as Hold.
 destruct (cfg_oldest_queue_head _ _ _ Hperm Hsorted Hin Hold) as [rest ->].
 assert (Hbranch:CollectingBranchBoundary.branch_supported program (order_pc state)=false).
 { eapply cfg_no_control_nonbranch; eauto. }
 pose proof (cfg_retirement_sequential_cursor _ _ _ _ _ _ _ Hretire Hbranch) as Hnext.
 pose proof (cfg_cursor_sequential_retire _ _ _ _ _ Hcursor Hbranch) as Htailcursor.
 inversion Hsorted as [|? ? Htailsorted Hall]; subst.
 destruct (cfg_assemble_sequential_balance _ _ _ _ _ _ _ _ _ Hstep) as [fresh [Heffect Hbalance]].
 unfold cfg_removed_occurrences in Hbalance; rewrite Hslot in Hbalance; cbn [cfg_live_occurrence cfg_occurrence_list app] in Hbalance.
 assert (Hafter:Permutation (branch_pending_occurrences (round_core_slots (machine_round_prepared_after prepared)))
 (rest++cfg_occurrence_list fresh)).
 { apply Permutation_cons_inv with (a:=round_core_task_occurrence task).
   eapply Permutation_trans; [apply Permutation_sym; exact Hbalance|].
   exact (Permutation_app_tail (cfg_occurrence_list fresh) Hperm). }
 destruct Heffect as [[-> Hfetch]|[-> Hfetch]].
 - cbn [cfg_occurrence_list] in Hafter; rewrite app_nil_r in Hafter.
   exists rest; split; [exact Hafter|]. split; [exact Htailsorted|]. rewrite Hnext,Hfetch; exact Htailcursor.
 - exists (rest++[InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)]).
   split; [exact Hafter|]. split.
   + pose proof (cfg_sorted_fresh_append _ _ _ Hfresh Hperm Hsorted eq_refl) as Happend.
     inversion Happend; assumption.
   + rewrite Hnext,Hfetch; apply cfg_cursor_fetch_append; auto.
Qed.
Theorem cfg_prepare_unselected_cursor program parameters state core published prepared :
 cfg_fresh core -> cfg_machine_cursor program state core ->
 cfg_selected_control program state core=None ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_machine_cursor program published (machine_round_prepared_after prepared).
Proof.
 intros Hfresh Hcursor Hselected. unfold cfg_prepare; rewrite Hselected.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[next retired]|] eqn:Hr; try discriminate.
   eapply cfg_assemble_retirement_cursor; eauto.
 - eapply cfg_assemble_no_retirement_cursor; eauto.
Qed.
From Stdlib Require Import Relation_Operators.
From WcetProof Require Import CfgLiveUniqueness CfgPipelineOrder CfgBranchDecision.
Theorem cfg_prepare_preserves_machine_cursor program parameters state core published prepared :
 cfg_fresh core -> cfg_live_unique core -> cfg_machine_cursor program state core ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_machine_cursor program published (machine_round_prepared_after prepared).
Proof.
 intros Hfresh Hunique Hcursor Hstep.
 destruct (cfg_selected_control program state core) as [index|] eqn:Hselected.
 - eapply cfg_prepare_selected_control_cursor; eauto.
 - eapply cfg_prepare_unselected_cursor; eauto.
Qed.
Definition cfg_cursor_invariant program (pair:order_state * machine_round_core) :=
 cfg_fresh (snd pair) /\ cfg_live_unique (snd pair) /\ cfg_machine_cursor program (fst pair) (snd pair).
Theorem cfg_cursor_invariant_step program parameters before after :
 cfg_cursor_invariant program before -> cfg_successful_step program parameters before after ->
 cfg_cursor_invariant program after.
Proof.
 intros [Hfresh [Hunique Hcursor]] [prepared [Hstep Hafter]].
 unfold cfg_cursor_invariant; rewrite Hafter.
 split; [eapply cfg_prepare_preserves_freshness; eauto|]. split.
 - eapply cfg_prepare_preserves_live_uniqueness; eauto.
 - eapply cfg_prepare_preserves_machine_cursor; eauto.
Qed.
Theorem cfg_cursor_invariant_prefix program parameters before after :
 clos_refl_trans _ (cfg_successful_step program parameters) before after ->
 cfg_cursor_invariant program before -> cfg_cursor_invariant program after.
Proof.
 intro Hrun; induction Hrun.
 - intro Hinv; eapply cfg_cursor_invariant_step; eauto.
 - auto.
 - auto.
Qed.
Theorem cfg_cursor_invariant_initial program model file entry state :
 order_pc state=entry -> cfg_cursor_invariant program (state,machine_round_initial model file entry).
Proof.
 intro Hpc; split; [apply cfg_initial_freshness|]. split; [apply cfg_initial_live_unique|].
 apply cfg_initial_machine_cursor; exact Hpc.
Qed.
Theorem cfg_initialized_mem_pc program parameters model file entry state after index task :
 order_pc state=entry ->
 clos_refl_trans _ (cfg_successful_step program parameters)
 (state,machine_round_initial model file entry) after ->
 nth_error (machine_round_slot_list (round_core_slots (snd after))) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 order_pc (fst after)=occurrence_address (round_core_task_occurrence task).
Proof.
 intros Hentry Hrun Hslot Hmem.
 pose proof (cfg_cursor_invariant_prefix _ _ _ _ Hrun
 (cfg_cursor_invariant_initial _ _ _ _ _ Hentry)) as [_ [_ Hcursor]].
 pose proof (cfg_prefix_pipeline_order _ _ _ _ Hrun (cfg_initial_pipeline_order _ _ _)) as Horder.
 eapply cfg_cursor_mem_address; eauto. eapply nth_error_In; exact Hslot.
Qed.
Theorem cfg_initialized_branch_retirement_progress program parameters model file entry state after index task :
 order_pc state=entry ->
 clos_refl_trans _ (cfg_successful_step program parameters)
 (state,machine_round_initial model file entry) after ->
 nth_error (machine_round_slot_list (round_core_slots (snd after))) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM -> cfg_is_branch program task=true ->
 exists next retired, cfg_retirement program (comparison_round_model program parameters)
 (fst after) (snd after) index=Some (next,retired).
Proof.
 intros Hentry Hrun Hslot Hmem Hbranch.
 eapply cfg_ordered_branch_retirement_progress; eauto.
 - eapply cfg_prefix_pipeline_order; [exact Hrun|apply cfg_initial_pipeline_order].
 - assert (Hinit:cfg_branch_invariant program (state,machine_round_initial model file entry)).
   { split; [apply cfg_initial_freshness|]. split; [apply cfg_initial_identity|].
     intros task0 Hin; simpl in Hin; intuition discriminate. }
   exact (proj2 (proj2 (cfg_prefix_branch_invariant _ _ _ _ Hrun Hinit))).
 - eapply cfg_initialized_mem_pc; eauto.
Qed.
