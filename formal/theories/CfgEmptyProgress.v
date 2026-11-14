(* SPDX-License-Identifier: BSD-3-Clause
   Empty pipelines refill through the existing issue/publication rules. *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity AssemblyOrderSemantics MachineRoundCore
 ComparisonRound CfgRound BranchFlagDependencies CfgExitCorrespondence.
Import ListNotations.

Lemma cfg_drained_slots core : cfg_drained core ->
 exists a b c,round_core_slots core=MachineRoundSlots
 (RoundReusable a) (RoundReusable b) (RoundReusable c).
Proof.
 unfold cfg_drained,branch_pending_occurrences.
 destruct (round_core_slots core) as [[a|a] [b|b] [c|c]]; simpl; try discriminate.
 intros; eauto.
Qed.

Theorem cfg_empty_successful_update_refills program parameters state core published prepared instruction :
 cfg_drained core -> program (round_core_fetch_pc core)=Some instruction ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 ~cfg_drained (machine_round_prepared_after prepared).
Proof.
 intros Hempty Hsource Hstep.
 destruct (cfg_drained_slots _ Hempty) as [a [b [c Hslots]]].
 unfold cfg_prepare,cfg_selected_control in Hstep; rewrite Hslots in Hstep.
 cbn [machine_round_slot_list machine_round_find_slot cfg_mem] in Hstep.
 unfold cfg_assemble in Hstep; rewrite Hslots in Hstep.
 destruct a,b,c;
 cbn [machine_round_reuse_index machine_round_slot_list machine_round_find_slot machine_round_is_old_done] in Hstep;
 unfold comparison_round_issue in Hstep; rewrite Hsource in Hstep;
 destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))); try discriminate;
 destruct (comparison_round_fetch_supported instruction); try discriminate;
 unfold cfg_slot in Hstep; rewrite Hslots in Hstep;
 cbn [round_core_slot0 round_core_slot1 round_core_slot2 machine_round_chosen] in Hstep;
 inversion Hstep; subst prepared published;
 unfold cfg_drained,branch_pending_occurrences;
 cbn [cfg_control_finish machine_round_publish_preparation machine_round_prepared_after
 machine_round_issue_occurrence machine_round_issue_slot machine_round_output_slot round_core_slots
 machine_round_chosen machine_round_slot_list]; discriminate.
Qed.

From Stdlib Require Import Lia Sorting.Permutation Sorting.Sorted.
From WcetProof Require Import CfgMachineCursor MachineComparisonCommit.
Lemma cfg_nonempty_cursor_has_oldest program state core :
 cfg_machine_cursor program state core -> ~cfg_drained core ->
 exists index task,nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) /\
 comparison_retirement_oldest task (round_core_slots core)=true.
Proof.
 intros [queue [Hperm [Hsorted Hcursor]]] Hnonempty.
 destruct queue as [|first rest].
 - exfalso; apply Hnonempty; unfold cfg_drained.
   apply Permutation_nil; apply Permutation_sym; exact Hperm.
 - assert (Hin:In first (branch_pending_occurrences (round_core_slots core))).
   { eapply Permutation_in; [apply Permutation_sym; exact Hperm|left; reflexivity]. }
   unfold branch_pending_occurrences in Hin; apply in_flat_map in Hin.
   destruct Hin as [[reuse|task] [Hslot Heq]]; simpl in Heq; [contradiction|].
   destruct Heq as [Heq|[]].
   destruct (In_nth_error _ _ Hslot) as [index Hindex].
   exists index,task; split; [exact Hindex|].
   unfold comparison_retirement_oldest; rewrite forallb_forall.
   intros other Hother; apply Nat.leb_le; rewrite Heq.
   assert (Hinqueue:In other (first::rest)) by (eapply Permutation_in; eauto).
   destruct Hinqueue as [<-|Hinqueue]; [lia|].
   inversion Hsorted as [|? ? Hrest Hall]; subst.
   rewrite Forall_forall in Hall; specialize (Hall other Hinqueue).
   unfold cfg_issue_before in Hall; lia.
Qed.

From WcetProof Require Import AssemblyValueSemantics CfgSequentialCursor CfgFetchAddresses
 CfgLocalTiming CfgServiceRealization CfgObservationAccounting LocalRoundTiming CollectingTimedRound.
Theorem cfg_initialized_live_retirement program parameters model file entry zero signed unsigned
 delay start departure prefixLabels prefixEvents state core clock :
 cfg_supported_source_image program ->
 local_pending_service (cfg_emitted_pending program parameters delay
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) start) departure delay ->
 cfg_completed_trace program parameters delay
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry)
 start prefixLabels prefixEvents (state,core) clock ->
 ~cfg_drained core ->
 exists after finish labels events,
 cfg_completed_trace program parameters delay (state,core) clock labels events after finish /\
 (0<cfg_retirement_count events)%nat.
Proof.
 intros Himage Hservice Hprefix Hlive.
 pose proof (cfg_cursor_invariant_prefix _ _ _ _ (cfg_completed_trace_erases _ _ _ _ _ _ _ _ _ Hprefix)
 (cfg_cursor_invariant_initial _ _ _ _ _ eq_refl)) as [_ [_ Hcursor]].
 destruct (cfg_nonempty_cursor_has_oldest _ _ _ Hcursor Hlive) as [index [task [Hslot Hold]]].
 destruct (cfg_initialized_oldest_timed_retirement _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Himage Hservice Hprefix Hslot Hold)
 as [after [finish [labels [events [pc [cache [Htrace [Hevent Hcharge]]]]]]]].
 exists after,finish,labels,events; split; [exact Htrace|eapply cfg_observed_retirement_positive; exact Hevent].
Qed.

Theorem cfg_initialized_nonterminal_retirement program parameters model file entry zero signed unsigned
 delay start departure prefixLabels prefixEvents state core clock instruction :
 cfg_supported_source_image program ->
 local_pending_service (cfg_emitted_pending program parameters delay
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) start) departure delay ->
 cfg_completed_trace program parameters delay
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry)
 start prefixLabels prefixEvents (state,core) clock ->
 program (order_pc state)=Some instruction ->
 exists after finish labels events,
 cfg_completed_trace program parameters delay (state,core) clock labels events after finish /\
 (0<cfg_retirement_count events)%nat.
Proof.
 intros Himage Hservice Hprefix Hsource.
 destruct (branch_pending_occurrences (round_core_slots core)) as [|first rest] eqn:Hpending.
 - assert (Hdrained:cfg_drained core) by exact Hpending.
   pose proof (cfg_completed_trace_erases _ _ _ _ _ _ _ _ _ Hprefix) as Hrun.
   pose proof (cfg_cursor_invariant_prefix _ _ _ _ Hrun (cfg_cursor_invariant_initial _ _ _ _ _ eq_refl)) as [_ [_ Hcursor]].
   pose proof (cfg_drained_cursor_agrees _ _ _ Hcursor Hdrained) as Hagree; cbn in Hagree.
   destruct (cfg_initialized_update_progress _ _ _ _ _ _ _ _ _ Himage Hrun) as [next [prepared Hprepare]].
   assert (Hlive:~cfg_drained (machine_round_prepared_after prepared)).
   { eapply cfg_empty_successful_update_refills; [exact Hdrained|rewrite <-Hagree; exact Hsource|exact Hprepare]. }
   destruct (cfg_reachable_update_completes _ _ _ _ _ _ _ _ _ _ _ _ _ Hservice Hprefix Hprepare) as [middleClock Hupdate].
   assert (Hfirst:cfg_completed_trace program parameters delay (state,core) clock
    [machine_local_prepared_label prepared] (machine_round_prepared_events prepared)
    (next,machine_round_prepared_after prepared) middleClock).
   { rewrite <- (app_nil_r (machine_round_prepared_events prepared)); econstructor; [exact Hupdate|constructor]. }
   pose proof (cfg_completed_trace_append _ _ _ _ _ _ _ _ _ _ _ _ _ Hprefix Hfirst) as Hextended.
   destruct (cfg_initialized_live_retirement _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Himage Hservice Hextended Hlive)
   as [after [finish [labels [events [Htrace Hpositive]]]]].
   exists after,finish,([machine_local_prepared_label prepared]++labels),(machine_round_prepared_events prepared++events).
   split; [eapply cfg_completed_trace_append; eauto|rewrite cfg_retirement_count_app; lia].
 - eapply cfg_initialized_live_retirement; [exact Himage|exact Hservice|exact Hprefix|].
   unfold cfg_drained; rewrite Hpending; discriminate.
Qed.

From WcetProof Require Import CfgExecutionProgress.
Theorem cfg_nonterminal_every_long_trace_retires program parameters model file entry zero signed unsigned
 delay start departure prefixLabels prefixEvents state core clock instruction :
 cfg_supported_source_image program ->
 local_pending_service (cfg_emitted_pending program parameters delay
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) start) departure delay ->
 cfg_completed_trace program parameters delay
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry)
 start prefixLabels prefixEvents (state,core) clock ->
 program (order_pc state)=Some instruction ->
 exists rounds,forall otherClock labels events after finish,
 cfg_completed_trace program parameters delay (state,core) otherClock labels events after finish ->
 (rounds<=length labels)%nat -> (0<cfg_retirement_count events)%nat.
Proof.
 intros Himage Hservice Hprefix Hsource.
 destruct (cfg_initialized_nonterminal_retirement _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Himage Hservice Hprefix Hsource)
 as [after [finish [labels [events [Htrace Hpositive]]]]].
 exists (length labels); intros otherClock otherLabels otherEvents otherAfter otherFinish Hother Hlength.
 destruct (cfg_completed_trace_event_prefix _ _ _ _ _ _ _ _ _ Htrace _ _ _ _ _ Hother Hlength) as [suffix ->].
 rewrite cfg_retirement_count_app; lia.
Qed.
