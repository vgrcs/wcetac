(* SPDX-License-Identifier: BSD-3-Clause
   Quantitative local progress of actual completed rounds. This is a phase
   argument, independent of loop counts and of instruction timing constants. *)
From Stdlib Require Import List Arith Lia Relation_Operators.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore MachineRoundOrdering MachineComparisonCommit
 CfgRound CfgLocalTiming CfgObservationAccounting CfgOldestProgress CfgRetirementEvents
 CfgTaskAdmission CfgResourceSeparation CfgFreshness CfgSequentialCursor CfgPipelineOrder CfgFetchAddresses CfgOperandProtection.
Import ListNotations.
Local Open Scope nat_scope.

Theorem cfg_oldest_retirement_free_distance program parameters model file entry zero signed unsigned delay
 before clock labels events after finish :
 cfg_completed_trace program parameters delay before clock labels events after finish ->
 forall state core index task,
 before=(state,core) ->
 clos_refl_trans _ (cfg_successful_step program parameters)
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) (state,core) ->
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
   pose proof (cfg_cursor_invariant_prefix _ _ _ _ Hrun (cfg_cursor_invariant_initial _ _ _ _ _ eq_refl)) as [Hfresh [Hunique Hcursor]].
   pose proof (cfg_prefix_pipeline_order _ _ _ _ Hrun (cfg_initial_pipeline_order _ _ _)) as [_ [Hordered [_ Hphase]]].
   pose proof (cfg_prefix_sources _ _ _ _ Hrun (cfg_initial_sources _ _ _ _)) as Hsources.
   pose proof (cfg_live_source _ _ _ _ Hsources Hslot) as Hadmit.
   destruct (round_core_task_phase task) eqn:Htaskphase.
   all: try (exfalso;
     pose proof (cfg_prefix_base_operand_invariant _ _ _ _ Hrun (cfg_initialized_base_operand_invariant _ _ _ _ _ _ _)) as [Hcoherent _];
     match goal with Hprepare:cfg_prepare _ _ _ _=RoundCoreSuccess _ |- _ =>
       destruct (cfg_mem_update_records_retirement _ _ _ _ _ _ _ _ Hunique Hphase Hcoherent Hslot Htaskphase Hprepare) as [_ Hevent]
     end;
     pose proof (cfg_observed_retirement_positive _ _ _ _ Hevent); lia).
   all: assert (Hnonmem:round_core_task_phase task<>RoundMEM) by (rewrite Htaskphase; discriminate).
   all: match goal with Hprepare:cfg_prepare _ _ _ _=RoundCoreSuccess _ |- _ =>
     destruct (cfg_oldest_nonmem_prepare_advances _ _ _ _ _ _ _ _ Hunique Hordered Hadmit Hslot Hold Hnonmem Hprepare)
     as [advanced [Hadvanced [Hocc Hrank]]];
     assert (Hsingle:cfg_successful_step program parameters (state0,core) (next,machine_round_prepared_after prepared))
       by (exists prepared; split; [exact Hprepare|reflexivity]);
     assert (Hnext:clos_refl_trans _ (cfg_successful_step program parameters)
       (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry)
       (next,machine_round_prepared_after prepared)) by (eapply rt_trans; [exact Hrun|apply rt_step; exact Hsingle]);
     assert (HnextOldest:comparison_retirement_oldest advanced (round_core_slots (machine_round_prepared_after prepared))=true)
       by (eapply cfg_surviving_oldest_stays_oldest; [exact Hfresh|eapply nth_error_In; exact Hslot|exact Hold|exact Hprepare|exact Hocc])
     end.
   all: specialize (IHHtrace _ _ _ _ eq_refl Hnext Hadvanced HnextOldest HfreeTail).
   all: rewrite Htaskphase in Hrank; simpl in Hrank; simpl; lia.
Qed.
From WcetProof Require Import CfgEmptyProgress CfgExitCorrespondence CfgMachineCursor BranchFlagDependencies.
Theorem cfg_nonterminal_retirement_free_distance program parameters model file entry zero signed unsigned delay
 state core clock labels events after finish instruction :
 clos_refl_trans _ (cfg_successful_step program parameters)
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) (state,core) ->
 program (order_pc state)=Some instruction ->
 cfg_completed_trace program parameters delay (state,core) clock labels events after finish ->
 cfg_retirement_count events=0 -> length labels<=4.
Proof.
 intros Hrun Hsource Htrace Hfree.
 pose proof (cfg_cursor_invariant_prefix _ _ _ _ Hrun (cfg_cursor_invariant_initial _ _ _ _ _ eq_refl)) as [_ [_ Hcursor]].
 destruct (branch_pending_occurrences (round_core_slots core)) as [|head rest] eqn:Hpending.
 - assert (Hdrained:cfg_drained core) by exact Hpending.
   pose proof (cfg_drained_cursor_agrees _ _ _ Hcursor Hdrained) as Hagree; cbn in Hagree.
   inversion Htrace; subst; [simpl; lia|].
   match goal with Hupdate:cfg_completed_update _ _ _ _ _ _ _ _ _ |- _ => inversion Hupdate; subst end.
   match goal with Hprepare:cfg_prepare _ _ _ _=RoundCoreSuccess _ |- _ =>
   assert (Hlive:~cfg_drained (machine_round_prepared_after prepared))
     by (eapply cfg_empty_successful_update_refills; [exact Hdrained|rewrite <-Hagree; exact Hsource|exact Hprepare]);
   assert (Hnext:clos_refl_trans _ (cfg_successful_step program parameters)
    (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry)
    (next,machine_round_prepared_after prepared))
     by (eapply rt_trans; [exact Hrun|apply rt_step; exists prepared; split; [exact Hprepare|reflexivity]])
   end.
   pose proof (cfg_cursor_invariant_prefix _ _ _ _ Hnext (cfg_cursor_invariant_initial _ _ _ _ _ eq_refl)) as [_ [_ HnextCursor]].
   destruct (cfg_nonempty_cursor_has_oldest _ _ _ HnextCursor Hlive) as [index [task [Hslot Hold]]].
   rewrite cfg_retirement_count_app in Hfree.
   match goal with Htail:cfg_completed_trace _ _ _ (next,_) _ _ _ _ _ |- _ =>
    pose proof (cfg_oldest_retirement_free_distance program parameters model file entry zero signed unsigned delay
      _ _ _ _ _ _ Htail _ _ _ _ eq_refl Hnext Hslot Hold ltac:(lia)) as Hdistance
   end. simpl; lia.
 - assert (Hlive:~cfg_drained core) by (unfold cfg_drained; rewrite Hpending; discriminate).
   destruct (cfg_nonempty_cursor_has_oldest _ _ _ Hcursor Hlive) as [index [task [Hslot Hold]]].
   pose proof (cfg_oldest_retirement_free_distance program parameters model file entry zero signed unsigned delay
    _ _ _ _ _ _ Htrace _ _ _ _ eq_refl Hrun Hslot Hold Hfree). lia.
Qed.
