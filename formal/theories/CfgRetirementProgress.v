(* SPDX-License-Identifier: BSD-3-Clause
   Retirement readiness derived from preserved machine invariants.
   Complete update progress and timing composition remain separate obligations. *)
From Stdlib Require Import List Bool ZArith Lia Relation_Operators Sorting.Permutation Sorting.Sorted.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 Word32 MachineInstructions MachineRetirement CfgBufferedEffects CfgStageProgress
 MachineRoundCore ComparisonRound MachineComparisonCommit CfgRound CfgFreshness
 CfgResourceSeparation CfgTaskAdmission CfgPipelineOrder CfgMachineCursor CfgSequentialCursor.
Import ListNotations.
Theorem cfg_comparison_retirement_ready program parameters state core index task base r k :
 cfg_sources_admitted program core ->
 cfg_base_operand_invariant program (state,core) ->
 cfg_pipeline_order_invariant core -> cfg_machine_cursor program state core ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 program (occurrence_address (round_core_task_occurrence task))=Some (OrderBase base) ->
 order_comparison base=Some (r,k) ->
 exists next retired, cfg_retirement program (comparison_round_model program parameters) state core index=Some (next,retired).
Proof.
 intros Hsources [Hcoherent [Hsep Hoperands]] Horder Hcursor Hslot Hmem Hlookup Hcmp.
 destruct (cfg_live_source _ _ _ _ Hsources Hslot) as [[instruction [Hsource Hsupported]] Hsavedpc].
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
Theorem cfg_initialized_comparison_retirement_progress program parameters model file entry zero signed unsigned after index task base r k :
 clos_refl_trans _ (cfg_successful_step program parameters)
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) after ->
 nth_error (machine_round_slot_list (round_core_slots (snd after))) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 program (occurrence_address (round_core_task_occurrence task))=Some (OrderBase base) ->
 order_comparison base=Some (r,k) ->
 exists next retired, cfg_retirement program (comparison_round_model program parameters)
 (fst after) (snd after) index=Some (next,retired).
Proof.
 intros Hrun Hslot Hmem Hlookup Hcmp. eapply cfg_comparison_retirement_ready; eauto.
 - eapply cfg_prefix_sources; [exact Hrun|apply cfg_initial_sources].
 - destruct after as [state core]; simpl in *.
   eapply cfg_prefix_base_operand_invariant; [exact Hrun|apply cfg_initialized_base_operand_invariant].
 - eapply cfg_prefix_pipeline_order; [exact Hrun|apply cfg_initial_pipeline_order].
 - exact (proj2 (proj2 (cfg_cursor_invariant_prefix _ _ _ _ Hrun (cfg_cursor_invariant_initial _ _ _ _ _ eq_refl)))).
Qed.

Lemma cfg_numeric_source_lookup program parameters task base instruction :
 program (occurrence_address (round_core_task_occurrence task))=Some (OrderBase base) ->
 occurrence_pc (Some (round_core_task_occurrence task))=PcOperand (round_core_task_sequential_pc task) ->
 comparison_round_numeric (OrderBase base)=Some instruction ->
 machine_round_instruction (comparison_round_model program parameters)
 (round_core_task_occurrence task)=Some instruction.
Proof.
 intros Hlookup Hpc Hnumeric.
 unfold machine_round_instruction,comparison_round_model,retirement_lookup; cbn [round_core_model_image].
 rewrite Hpc,Hlookup,Hnumeric.
 destruct base; simpl in Hnumeric; try discriminate;
 destruct (loop_regular destination && loop_regular source) eqn:Hregs; try discriminate;
 inversion Hnumeric; subst; destruct destination,source; simpl in Hregs; try discriminate; reflexivity.
Qed.

(* This connects an EX-produced buffer to current architectural operands. It is
   valid for any state satisfying the invariants, not only reachable states. *)
Theorem cfg_numeric_buffer_matches_architecture program parameters state core index task base instruction :
 cfg_sources_admitted program core ->
 cfg_base_operand_invariant program (state,core) ->
 cfg_numeric_buffers (comparison_round_model program parameters) core ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 program (occurrence_address (round_core_task_occurrence task))=Some (OrderBase base) ->
 comparison_round_numeric (OrderBase base)=Some instruction ->
 machine_eval_concrete (Some (round_core_task_occurrence task))
 (loop_registers (order_core state)) instruction=Some (round_core_task_results task).
Proof.
 intros Hsources [Hcoherent [Hsep Hoperands]] Hbuffers Hslot Hmem Hlookup Hnumeric.
 destruct (cfg_live_source _ _ _ _ Hsources Hslot) as [_ Hsaved].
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

Lemma cfg_numeric_commit_agrees architecture current dst value pc :
 (forall key,(key<15)%nat -> current key=architecture key) ->
 cfg_registers_agree (register_write architecture dst value)
 (register_write (machine_commit current [(dst,value)]) R15 (word_wrap pc))=true.
Proof.
 intro Hcoherent. unfold cfg_registers_agree; apply forallb_forall.
 intros key Hin; apply in_seq in Hin as [_ Hkey]; apply Z.eqb_eq.
 cbn [machine_commit retirement_finish_concrete retirement_registers].
 unfold register_write; cbn [register_key canonical_register register_tag].
 assert (Hpc:Nat.eqb key 15=false) by (apply Nat.eqb_neq; lia).
 rewrite Hpc. destruct (Nat.eqb key (register_key dst)); [reflexivity|symmetry; apply Hcoherent; exact Hkey].
Qed.

Theorem cfg_numeric_retirement_ready program parameters state core index task base instruction :
 cfg_sources_admitted program core ->
 cfg_base_operand_invariant program (state,core) ->
 cfg_numeric_buffers (comparison_round_model program parameters) core ->
 cfg_pipeline_order_invariant core -> cfg_machine_cursor program state core ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 program (occurrence_address (round_core_task_occurrence task))=Some (OrderBase base) ->
 comparison_round_numeric (OrderBase base)=Some instruction ->
 exists next retired, cfg_retirement program (comparison_round_model program parameters) state core index=Some (next,retired).
Proof.
 intros Hsources Hoperands Hbuffers Horder Hcursor Hslot Hmem Hlookup Hnumeric.
 pose proof (cfg_numeric_buffer_matches_architecture _ _ _ _ _ _ _ _ Hsources Hoperands Hbuffers Hslot Hmem Hlookup Hnumeric) as Hbuffer.
 destruct (cfg_live_source _ _ _ _ Hsources Hslot) as [_ Hsaved].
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
 destruct Hoperands as [Hcoherent _]; cbn [fst snd] in Hcoherent.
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

Theorem cfg_initialized_numeric_retirement_progress program parameters model file entry zero signed unsigned after index task base instruction :
 clos_refl_trans _ (cfg_successful_step program parameters)
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) after ->
 nth_error (machine_round_slot_list (round_core_slots (snd after))) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 program (occurrence_address (round_core_task_occurrence task))=Some (OrderBase base) ->
 comparison_round_numeric (OrderBase base)=Some instruction ->
 exists next retired, cfg_retirement program (comparison_round_model program parameters)
 (fst after) (snd after) index=Some (next,retired).
Proof.
 intros Hrun Hslot Hmem Hlookup Hnumeric. eapply cfg_numeric_retirement_ready; eauto.
 - eapply cfg_prefix_sources; [exact Hrun|apply cfg_initial_sources].
 - destruct after as [state core]; simpl in *.
   eapply cfg_prefix_base_operand_invariant; [exact Hrun|apply cfg_initialized_base_operand_invariant].
 - eapply cfg_prefix_numeric_buffers; [exact Hrun|apply cfg_initial_numeric_buffers].
 - eapply cfg_prefix_pipeline_order; [exact Hrun|apply cfg_initial_pipeline_order].
 - exact (proj2 (proj2 (cfg_cursor_invariant_prefix _ _ _ _ Hrun (cfg_cursor_invariant_initial _ _ _ _ _ eq_refl)))).
Qed.

(* Uniform readiness: no caller-supplied instruction classification is needed. *)
Theorem cfg_supported_retirement_ready program parameters state core index task :
 cfg_sources_admitted program core ->
 cfg_base_operand_invariant program (state,core) ->
 cfg_numeric_buffers (comparison_round_model program parameters) core ->
 cfg_pipeline_order_invariant core -> cfg_machine_cursor program state core ->
 CfgBranchDecision.cfg_branch_decisions program state core ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 exists next retired, cfg_retirement program (comparison_round_model program parameters) state core index=Some (next,retired).
Proof.
 intros Hsources Hoperands Hbuffers Horder Hcursor Hbranches Hslot Hmem.
 destruct (cfg_live_source _ _ _ _ Hsources Hslot) as [[instruction [Hlookup Hsupported]] Hsaved].
 destruct instruction as [base|condition target].
 - destruct (order_comparison base) as [[r k]|] eqn:Hcmp.
   + eapply cfg_comparison_retirement_ready; eauto.
   + assert (Hnumeric:exists numeric,comparison_round_numeric (OrderBase base)=Some numeric).
     { unfold comparison_round_fetch_supported,comparison_round_keys in Hsupported; rewrite Hcmp in Hsupported.
       destruct (comparison_round_numeric (OrderBase base)); simpl in Hsupported; try discriminate; eauto. }
     destruct Hnumeric as [numeric Hnumeric]. eapply cfg_numeric_retirement_ready; eauto.
 - eapply cfg_ordered_branch_retirement_progress; eauto.
   + unfold cfg_is_branch,CollectingBranchBoundary.branch_supported; rewrite Hlookup; reflexivity.
   + eapply cfg_cursor_mem_address; eauto. eapply nth_error_In; exact Hslot.
Qed.

Lemma cfg_find_some predicate slots start index :
 machine_round_find_slot predicate slots start=Some index ->
 exists offset slot, index=(start+offset)%nat /\ nth_error slots offset=Some slot /\ predicate slot=true.
Proof.
 revert start; induction slots as [|head tail IH]; intros start H; [discriminate|].
 cbn [machine_round_find_slot] in H. destruct (predicate head) eqn:Hp.
 - inversion H; subst index. exists 0%nat,head; simpl; auto.
 - destruct (IH (S start) H) as [offset [slot [Hi [Hs Hyes]]]].
   exists (S offset),slot; split; [lia|simpl; auto].
Qed.
Lemma cfg_mem_selector_covers core :
 CfgLiveUniqueness.cfg_live_unique core -> cfg_phase_serial_unique RoundMEM core ->
 forall index task,
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 machine_round_chosen (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) index=true.
Proof.
 intros Hunique Hphase index task Hslot Hmem.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [chosen|] eqn:Hfind.
 - destruct (cfg_find_some _ _ _ _ Hfind) as [offset [slot [Heq [Hfound Hyes]]]].
   simpl in Heq; subst offset. destruct slot as [reuse|other]; [discriminate|].
   unfold cfg_mem in Hyes; destruct (round_core_task_phase other) eqn:Hother; try discriminate.
   assert (Hindex:index=chosen) by (eapply CfgLiveUniqueness.cfg_phase_unique_slot; eauto).
   subst index; unfold machine_round_chosen; apply Nat.eqb_refl.
 - pose proof (cfg_find_none _ _ _ Hfind (RoundActive task) (nth_error_In _ _ Hslot)) as Hfalse.
   unfold cfg_mem in Hfalse; rewrite Hmem in Hfalse; discriminate.
Qed.

Lemma cfg_slot_progress_with_retirement program parameters state core retiring retired index slot :
 cfg_sources_admitted program core ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some slot ->
 (forall task,slot=RoundActive task -> round_core_task_phase task=RoundMEM -> machine_round_chosen retiring index=true) ->
 exists output, cfg_slot program (comparison_round_model program parameters) state core retiring retired index slot=RoundCoreSuccess output.
Proof.
 intros Hsources Hslot Hmem.
 destruct (machine_round_chosen retiring index) eqn:Hchosen.
 - unfold cfg_slot; rewrite Hchosen; eexists; reflexivity.
 - destruct slot as [reuse|task].
   + unfold cfg_slot; rewrite Hchosen; eexists; reflexivity.
   + assert (Hnot:round_core_task_phase task<>RoundMEM) by (intro H; specialize (Hmem task eq_refl H); congruence).
     destruct (cfg_nonretiring_slot_progress program parameters state core index task
       (cfg_live_source _ _ _ _ Hsources Hslot) Hnot) as [output [Houtput _]].
     exists output; unfold cfg_slot in *; rewrite Hchosen; exact Houtput.
Qed.

(* Only an actual fetch needs a supported PC operand and instruction. *)
Definition cfg_fetch_admitted program core :=
 forall instruction,program (round_core_fetch_pc core)=Some instruction ->
 comparison_round_fetch_supported instruction=true /\
 exists pc,occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core)
 (round_core_fetch_pc core)))=PcOperand pc.
Lemma cfg_issue_progress program parameters core :
 cfg_fetch_admitted program core ->
 exists issue,comparison_round_issue program (comparison_round_model program parameters) core=RoundCoreSuccess issue.
Proof.
 intro Hfetch; destruct (program (round_core_fetch_pc core)) as [instruction|] eqn:Hlookup.
 - destruct (Hfetch _ Hlookup) as [Hsupported [pc Hpc]].
   eapply cfg_supported_source_issue_progress; eauto.
 - rewrite cfg_absent_source_issue by exact Hlookup; eauto.
Qed.

Theorem cfg_assemble_progress program parameters state core next retiring retired selected :
 cfg_sources_admitted program core -> cfg_fetch_admitted program core ->
 (forall index task,nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM -> machine_round_chosen retiring index=true) ->
 exists prepared,cfg_assemble program (comparison_round_model program parameters) state core next retiring retired selected=RoundCoreSuccess (next,prepared).
Proof.
 intros Hsources Hfetch Hmem.
 assert (Hslots:forall index slot,nth_error (machine_round_slot_list (round_core_slots core)) index=Some slot ->
 exists output,cfg_slot program (comparison_round_model program parameters) state core retiring retired index slot=RoundCoreSuccess output).
 { intros index slot Hslot. eapply cfg_slot_progress_with_retirement; eauto.
   intros task Heq Hphase; subst slot; eapply Hmem; eauto. }
 destruct (Hslots 0%nat (round_core_slot0 (round_core_slots core)) eq_refl) as [first Hfirst].
 destruct (Hslots 1%nat (round_core_slot1 (round_core_slots core)) eq_refl) as [second Hsecond].
 destruct (Hslots 2%nat (round_core_slot2 (round_core_slots core)) eq_refl) as [third Hthird].
 destruct (cfg_issue_progress program parameters core Hfetch) as [issue Hissue].
 unfold cfg_assemble; rewrite Hfirst,Hsecond,Hthird.
 destruct selected; destruct (machine_round_reuse_index (round_core_slots core)); try rewrite Hissue; eexists; reflexivity.
Qed.

Definition cfg_control_selection_safe program state core :=
 forall index,cfg_selected_control program state core=Some index ->
 exists task,nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) /\
 comparison_retirement_oldest task (round_core_slots core)=true.

(* Complete-update existence, with the two outstanding interface invariants
   explicit. This theorem asserts neither eventual advancement nor termination. *)
Theorem cfg_prepare_progress program parameters state core :
 cfg_sources_admitted program core ->
 cfg_base_operand_invariant program (state,core) ->
 cfg_numeric_buffers (comparison_round_model program parameters) core ->
 cfg_pipeline_order_invariant core -> cfg_machine_cursor program state core ->
 CfgBranchDecision.cfg_branch_decisions program state core ->
 CfgLiveUniqueness.cfg_live_unique core ->
 cfg_fetch_admitted program core -> cfg_control_selection_safe program state core ->
 exists next prepared,cfg_prepare program parameters state core=RoundCoreSuccess (next,prepared).
Proof.
 intros Hsources Hoperands Hbuffers Horder Hcursor Hbranches Hunique Hfetch Hcontrol.
 assert (Hsafe:match cfg_selected_control program state core with
 | None=>true
 | Some index=>match nth_error (machine_round_slot_list (round_core_slots core)) index with
   | Some (RoundActive task)=>comparison_retirement_oldest task (round_core_slots core)
   | _=>false end end=true).
 { destruct (cfg_selected_control program state core) as [index|] eqn:Hselected; [|reflexivity].
   destruct (Hcontrol _ Hselected) as [task [Hslot Hold]]. rewrite Hslot; exact Hold. }
 assert (Hcover:forall index task,nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 machine_round_chosen (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) index=true).
 { apply cfg_mem_selector_covers; [exact Hunique|exact (proj2 (proj2 (proj2 Horder)))]. }
 unfold cfg_prepare; rewrite Hsafe.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|] eqn:Hfind.
 - destruct (cfg_find_some _ _ _ _ Hfind) as [offset [slot [Heq [Hslot Hmem]]]].
   simpl in Heq; subst offset. destruct slot as [reuse|task]; [discriminate|].
   unfold cfg_mem in Hmem; destruct (round_core_task_phase task) eqn:Hphase; try discriminate.
   destruct (cfg_supported_retirement_ready _ _ _ _ _ _ Hsources Hoperands Hbuffers Horder Hcursor Hbranches Hslot Hphase) as [next [retired Hretire]].
   rewrite Hretire. destruct (cfg_assemble_progress program parameters state core next (Some index) (Some retired)
     (cfg_selected_control program state core) Hsources Hfetch Hcover) as [prepared Hprepared].
   exists next,prepared; exact Hprepared.
 - destruct (cfg_assemble_progress program parameters state core state None None
     (cfg_selected_control program state core) Hsources Hfetch Hcover) as [prepared Hprepared].
   exists state,prepared; exact Hprepared.
Qed.

(* Sequential issue and control flushing must justify this representation
   invariant; the cursor relation alone deliberately forgets a branch suffix. *)
Definition cfg_pending_address_unique core := forall first second,
 In first (BranchFlagDependencies.branch_pending_occurrences (round_core_slots core)) ->
 In second (BranchFlagDependencies.branch_pending_occurrences (round_core_slots core)) ->
 occurrence_address first=occurrence_address second -> first=second.
Theorem cfg_distinct_addresses_make_selection_safe program state core :
 cfg_machine_cursor program state core -> cfg_pending_address_unique core ->
 cfg_control_selection_safe program state core.
Proof.
 intros [queue [Hperm [Hsorted Hcursor]]] Hunique index Hselected.
 unfold cfg_selected_control in Hselected.
 destruct (cfg_find_some _ _ _ _ Hselected) as [offset [slot [Heq [Hslot Htest]]]].
 simpl in Heq; subst offset. destruct slot as [reuse|task]; [discriminate|].
 apply andb_true_iff in Htest as [Hbranch Haddress]; apply Z.eqb_eq in Haddress.
 assert (Hpending:In (round_core_task_occurrence task)
 (BranchFlagDependencies.branch_pending_occurrences (round_core_slots core))).
 { apply BranchFlagDependencies.branch_pending_active; eapply nth_error_In; exact Hslot. }
 assert (Hqueue:In (round_core_task_occurrence task) queue) by (eapply Permutation_in; eauto).
 destruct queue as [|head tail]; [contradiction|].
 assert (Hhead:head=round_core_task_occurrence task).
 { apply Hunique; [eapply Permutation_in; [apply Permutation_sym; exact Hperm|left; reflexivity]|exact Hpending|].
   rewrite (CfgCursorPath.cfg_cursor_head_address _ _ _ _ _ Hcursor); symmetry; exact Haddress. }
 subst head. exists task; split; [exact Hslot|].
 unfold comparison_retirement_oldest; apply forallb_forall.
 intros other Hother; apply Nat.leb_le.
 assert (Hin:In other (round_core_task_occurrence task::tail)) by (eapply Permutation_in; eauto).
 destruct Hin as [<-|Hin]; [lia|].
 inversion Hsorted as [|? ? Htail Hall]; subst.
 rewrite Forall_forall in Hall; specialize (Hall other Hin); unfold cfg_issue_before in Hall; lia.
Qed.
