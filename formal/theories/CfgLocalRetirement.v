(* SPDX-License-Identifier: BSD-3-Clause
   Retirement readiness derived from preserved machine invariants.
   Complete update progress and timing composition remain separate obligations. *)
From Stdlib Require Import List Bool ZArith Lia Relation_Operators Sorting.Permutation Sorting.Sorted.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 Word32 MachineInstructions MachineRetirement CfgBufferedEffects CfgStageProgress
 MachineRoundCore ComparisonRound MachineComparisonCommit CfgRound CfgFreshness
 CfgResourceSeparation CfgTaskAdmission CfgPipelineOrder CfgMachineCursor CfgSequentialCursor CfgRetirementProgress.
Import ListNotations.
Theorem cfg_comparison_retirement_ready_local program parameters state core index task base r k :
 cfg_task_admitted program task ->
 (forall key,(key<15)%nat -> round_core_registers core key=loop_registers(order_core state) key) ->
 cfg_base_operands_current program core ->
 cfg_pipeline_order_invariant core -> cfg_machine_cursor program state core ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 program (occurrence_address (round_core_task_occurrence task))=Some (OrderBase base) ->
 order_comparison base=Some (r,k) ->
 exists next retired, cfg_retirement program (comparison_round_model program parameters) state core index=Some (next,retired).
Proof.
 intros Hsources Hcoherent Hoperands Horder Hcursor Hslot Hmem Hlookup Hcmp.
 destruct Hsources as [[instruction [Hsource Hsupported]] Hsavedpc].
 rewrite Hlookup in Hsource; inversion Hsource; subst instruction.
 pose proof (cfg_supported_comparison_regular _ _ _ Hsupported Hcmp) as Hregular.
 assert (Hin:In (RoundActive task) (machine_round_slot_list (round_core_slots core))) by (eapply nth_error_In; exact Hslot).
 pose proof (cfg_cursor_mem_address _ _ _ _ Hcursor Horder Hin Hmem) as Hpc.
 destruct Horder as [_ [Hordered [_ Hmemunique]]].
 pose proof (cfg_ordered_mem_oldest _ _ Hordered Hmemunique Hin Hmem) as Hold.
 assert (Holder:forall other,In other (BranchFlagDependencies.branch_pending_occurrences (round_core_slots core)) ->
 (occurrence_number (round_core_task_occurrence task)<=occurrence_number other)%nat).
 { unfold comparison_retirement_oldest in Hold; rewrite forallb_forall in Hold.
   intros other Ho; apply Nat.leb_le,Hold; exact Ho. }
 destruct (cfg_comparison_progress_from_operands _ _ _ _ _ _ _ _ Hcoherent Hoperands Hslot Hmem Hlookup Hcmp Hregular Hpc Holder)
 as [next [after [event Hcommit]]].
 exists next,(MachineRoundRetirement (round_core_registers after) event).
 unfold cfg_retirement; rewrite Hslot,Hmem,Hold,Hpc,Z.eqb_refl; simpl.
 cbn [fst snd] in Hcommit. rewrite Hlookup,Hcmp,Hcommit; reflexivity.
Qed.

Theorem cfg_numeric_buffer_matches_architecture_local program parameters state core index task base instruction :
 cfg_task_admitted program task ->
 (forall key,(key<15)%nat -> round_core_registers core key=loop_registers(order_core state) key) ->
 cfg_base_operands_current program core ->
 cfg_numeric_buffers (comparison_round_model program parameters) core ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 program (occurrence_address (round_core_task_occurrence task))=Some (OrderBase base) ->
 comparison_round_numeric (OrderBase base)=Some instruction ->
 machine_eval_concrete (Some (round_core_task_occurrence task))
 (loop_registers (order_core state)) instruction=Some (round_core_task_results task).
Proof.
 intros Hsources Hcoherent Hoperands Hbuffers Hslot Hmem Hlookup Hnumeric.
 destruct Hsources as [_ Hsaved].
 pose proof (cfg_numeric_source_lookup program parameters task base instruction Hlookup Hsaved Hnumeric) as Hmodel.
 assert (Hin:In (RoundActive task) (machine_round_slot_list (round_core_slots core))) by (eapply nth_error_In; exact Hslot).
 unfold cfg_numeric_buffers in Hbuffers; rewrite Forall_forall in Hbuffers.
 pose proof (Hbuffers _ Hin instruction Hmem Hmodel) as Hbuffer.
 destruct base; simpl in Hnumeric; try discriminate;
 destruct (loop_regular destination && loop_regular source) eqn:Hregs; try discriminate;
 inversion Hnumeric; subst instruction; apply andb_true_iff in Hregs as [Hd Hs].
 all: assert (Hsrc: register_read (round_core_task_operands task) source =
 register_read (loop_registers (order_core state)) source).
 all: try (unfold register_read; rewrite <- Hcoherent by (apply Nat.ltb_lt; exact Hs);
 eapply Hoperands; [exact Hin|right; exact Hmem|exact Hlookup| | |apply Nat.ltb_lt; exact Hs];
 [unfold comparison_round_keys,comparison_round_numeric; cbn [order_comparison]; rewrite Hd,Hs; reflexivity|
 unfold machine_dependency_keys,machine_register_keys; rewrite nodup_In; simpl; auto]).
 all: rewrite cfg_numeric_immediate_semantics in Hbuffer by auto;
 rewrite cfg_numeric_immediate_semantics by auto;
 rewrite Hsrc in Hbuffer; exact Hbuffer.
Qed.


Theorem cfg_numeric_retirement_ready_local program parameters state core index task base instruction :
 cfg_task_admitted program task ->
 (forall key,(key<15)%nat -> round_core_registers core key=loop_registers(order_core state) key) ->
 cfg_base_operands_current program core ->
 cfg_numeric_buffers (comparison_round_model program parameters) core ->
 cfg_pipeline_order_invariant core -> cfg_machine_cursor program state core ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 program (occurrence_address (round_core_task_occurrence task))=Some (OrderBase base) ->
 comparison_round_numeric (OrderBase base)=Some instruction ->
 exists next retired, cfg_retirement program (comparison_round_model program parameters) state core index=Some (next,retired).
Proof.
 intros Hsources Hcoherent Hoperands Hbuffers Horder Hcursor Hslot Hmem Hlookup Hnumeric.
 pose proof (cfg_numeric_buffer_matches_architecture_local _ _ _ _ _ _ _ _ Hsources Hcoherent Hoperands Hbuffers Hslot Hmem Hlookup Hnumeric) as Hbuffer.
 destruct Hsources as [_ Hsaved].
 pose proof (cfg_numeric_source_lookup program parameters task base instruction Hlookup Hsaved Hnumeric) as Hmodel.
 assert (Hsavedpc:round_core_task_sequential_pc task=(occurrence_address (round_core_task_occurrence task)+4)%Z).
 { unfold occurrence_pc in Hsaved.
   destruct ((0 <=? occurrence_address (round_core_task_occurrence task)) &&
   (occurrence_address (round_core_task_occurrence task) <=? 4294967291) &&
   (occurrence_address (round_core_task_occurrence task) mod 4 =? 0))%Z; inversion Hsaved; reflexivity. }
 assert (Hin:In (RoundActive task) (machine_round_slot_list (round_core_slots core))) by (eapply nth_error_In; exact Hslot).
 pose proof (cfg_cursor_mem_address _ _ _ _ Hcursor Horder Hin Hmem) as Hpc.
 destruct Horder as [_ [Hordered [_ Hmemunique]]].
 pose proof (cfg_ordered_mem_oldest _ _ Hordered Hmemunique Hin Hmem) as Hold.

 destruct base; simpl in Hnumeric; try discriminate;
 destruct (loop_regular destination && loop_regular source) eqn:Hregs; try discriminate;
 inversion Hnumeric; subst instruction; apply andb_true_iff in Hregs as [Hd Hs].
 all: rewrite cfg_numeric_immediate_semantics in Hbuffer by auto;
 injection Hbuffer as Hresults.
 all: unfold cfg_retirement; rewrite Hslot,Hmem,Hold,Hpc,Z.eqb_refl; simpl;
 rewrite Hlookup; cbn [order_comparison];
 unfold order_next; rewrite Hpc,Hlookup;
 cbn [loop_next]; rewrite Hd,Hs;
 cbn [andb option_map order_after order_comparison];
 unfold machine_round_advance_slot; rewrite Hmodel,Hmem,<-Hresults;
 cbn [machine_round_output_retirement machine_round_retired_registers order_core loop_registers];
 rewrite cfg_numeric_commit_agrees by exact Hcoherent;
 unfold cfg_retired_pc_agrees;
 cbn [machine_round_retired_event retirement_finish_concrete retirement_next_pc order_pc order_core loop_pc];
 change (loop_pc (order_core state)=occurrence_address (round_core_task_occurrence task)) in Hpc;
 rewrite Hsavedpc,Hpc,Z.eqb_refl; eexists; eexists; reflexivity.
Qed.
