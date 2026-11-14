(* SPDX-License-Identifier: BSD-3-Clause
   Live instructions retain supported source identity and the fetched PC operand.
   This invariant is derived from issue and update rules, not assumed from a producer. *)
From Stdlib Require Import List Bool ZArith Relation_Operators.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore ComparisonRound CfgRound CfgOccurrenceOrigin CfgResourceSeparation CfgFreshness AssemblyMemoryCFG MemoryPipelineRound MemoryPipelineProgress.
Import ListNotations.
Lemma memory_slot_identity p model state core retiring retired index slot output after :
 memory_pipeline_slot p model state core retiring retired index slot=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after ->
 exists before,slot=RoundActive before /\
 round_core_task_occurrence after=round_core_task_occurrence before /\
 round_core_task_sequential_pc after=round_core_task_sequential_pc before.
Proof.
 unfold memory_pipeline_slot,memory_pipeline_other_slot,memory_pipeline_branch,
 comparison_round_base_stage,comparison_round_comparison_stage,machine_round_advance_slot.
 intro H. repeat match goal with
 | H : context[match ?x with _=>_ end] |- _ =>destruct x eqn:?; simpl in H; try discriminate
 end; inversion H; subst; intro Ho; inversion Ho; subst; eexists; repeat split; reflexivity.
Qed.
Definition memory_slot_source p slot := match slot with
 | RoundReusable _=>True | RoundActive task=>memory_pipeline_task_admitted p task end.
Definition memory_sources p core := Forall(memory_slot_source p)(machine_round_slot_list(round_core_slots core)).
Lemma memory_slot_preserves_source p model state core retiring retired index slot output :
 memory_slot_source p slot -> memory_pipeline_slot p model state core retiring retired index slot=RoundCoreSuccess output ->
 memory_slot_source p (machine_round_output_slot output).
Proof.
 intros Had Hstep; destruct(machine_round_output_slot output) as [reuse|after] eqn:Ho; [exact I|].
 destruct(memory_slot_identity _ _ _ _ _ _ _ _ _ _ Hstep Ho) as [before [Hslot [Hocc Hpc]]]; subst slot.
 unfold memory_slot_source,memory_pipeline_task_admitted in *; rewrite Hocc,Hpc; exact Had.
Qed.
Lemma memory_issue_source p model core issue :
 memory_pipeline_issue p model core=RoundCoreSuccess issue ->
 memory_slot_source p (machine_round_issue_slot issue).
Proof.
 unfold memory_pipeline_issue.
 destruct (memory_cfg_image p (round_core_fetch_pc core)) as [instruction|] eqn:Hlookup.
 - destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))) eqn:Hpc; try discriminate.
   destruct (memory_pipeline_supported instruction) eqn:Hs; try discriminate.
   intro H; inversion H; subst. split; [exists instruction; auto|exact Hpc].
 - intro H; inversion H; exact I.
Qed.
Theorem memory_assemble_slot_property (P:machine_round_slot->Prop) p model state core next retiring retired selected published prepared :
 P (RoundReusable RoundReady) ->
 (forall issue, memory_pipeline_issue p model core=RoundCoreSuccess issue -> P (machine_round_issue_slot issue)) ->
 (forall index slot output, In slot (machine_round_slot_list (round_core_slots core)) ->
 memory_pipeline_slot p model (fst state) core retiring retired index slot=RoundCoreSuccess output -> P (machine_round_output_slot output)) ->
 memory_pipeline_assemble p model state core next retiring retired selected=RoundCoreSuccess (published,prepared) ->
 Forall P (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))).
Proof.
 intros Hready Hfresh Hslot. unfold memory_pipeline_assemble.
 remember (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>memory_pipeline_issue p model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end) as issued eqn:Hi.
 destruct issued as [issue|reason]; try discriminate.
 assert (Hissue:P (machine_round_issue_slot issue)).
 { destruct selected; destruct (machine_round_reuse_index (round_core_slots core));
 try (inversion Hi; exact Hready). apply Hfresh; auto. }
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 0 (round_core_slot0 (round_core_slots core))) as [first|reason] eqn:H0; try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 1 (round_core_slot1 (round_core_slots core))) as [second|reason] eqn:H1; try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 2 (round_core_slot2 (round_core_slots core))) as [third|reason] eqn:H2; try discriminate.
 intro H; inversion H; subst prepared published.
 apply cfg_finish_slot_property; auto. apply cfg_publish_slot_property; auto.
 all: eapply Hslot; [|eassumption].
 all: unfold machine_round_slot_list; simpl; auto.
Qed.
Theorem memory_assemble_preserves_sources p model state core next retiring retired selected published prepared :
 memory_sources p core ->
 memory_pipeline_assemble p model state core next retiring retired selected=RoundCoreSuccess (published,prepared) ->
 memory_sources p (machine_round_prepared_after prepared).
Proof.
 intro Hadmit. apply memory_assemble_slot_property; [exact I|apply memory_issue_source|].
 intros index slot output Hin Hstep. eapply memory_slot_preserves_source; [|exact Hstep].
 unfold memory_sources in Hadmit; rewrite Forall_forall in Hadmit; apply Hadmit; exact Hin.
Qed.
Theorem memory_prepare_preserves_sources p parameters state core published prepared :
 memory_sources p core ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 memory_sources p (machine_round_prepared_after prepared).
Proof.
 intro Hadmit. unfold memory_pipeline_prepare.
 destruct (match cfg_selected_control (memory_pipeline_order_image p) (fst state) core with None=>true | Some index=>
 match nth_error (machine_round_slot_list (round_core_slots core)) index with
 | Some (RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)
 | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (memory_pipeline_retirement p (comparison_round_model (memory_pipeline_order_image p) parameters) state core index) as [[next retired]|]; try discriminate.
   apply memory_assemble_preserves_sources; exact Hadmit.
 - apply memory_assemble_preserves_sources; exact Hadmit.
Qed.
Theorem memory_initial_sources p model file entry : memory_sources p (machine_round_initial model file entry).
Proof. repeat constructor. Qed.
