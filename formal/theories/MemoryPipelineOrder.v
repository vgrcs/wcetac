(* SPDX-License-Identifier: BSD-3-Clause
   In-order phase progression for the integrated CFG rounds. Occurrence serials
   order live tasks; program addresses may repeat or move backwards. *)
From Stdlib Require Import List Bool Arith Lia Relation_Operators.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineRoundOrdering
 AssemblyOrderSemantics ComparisonRound CfgRound CfgFreshness CfgOccurrenceOrigin
 BranchFlagDependencies MachineComparisonCommit CfgPipelineOrder AssemblyMemoryCFG MemoryPipelineRound MemoryPipelineFreshness MemoryPipelineOperands.
Import ListNotations.
Lemma memory_slot_order_survivor p model state core retiring retired index slot output after :
 nth_error(machine_round_slot_list(round_core_slots core)) index=Some slot ->
 memory_pipeline_slot p model state core retiring retired index slot=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after -> cfg_order_survivor core after.
Proof.
 intros Hslot; unfold memory_pipeline_slot; destruct(machine_round_chosen retiring index); [intro H; inversion H; discriminate|].
 destruct slot as [reuse|before]; [intro H; inversion H; discriminate|].
 unfold memory_pipeline_other_slot,memory_pipeline_branch,comparison_round_base_stage,
 comparison_round_comparison_stage,machine_round_advance_slot.
 intro H. repeat match goal with
 | H:context[match ?x with _=>_ end] |- _=>destruct x eqn:?; simpl in H; try discriminate end;
 inversion H; subst; intro Ho; inversion Ho; subst.
 all: exists index; eexists; split; [exact Hslot|].
 all: unfold cfg_order_shape; simpl; split; [reflexivity|].
 all: repeat match goal with Hphase:round_core_task_phase ?task = ?phase |- context[round_core_task_phase ?task]=>rewrite Hphase end.
 all: repeat match goal with Hg:_ && _ = true |- _=>apply andb_true_iff in Hg as [? ?] end; auto.
Qed.
Lemma memory_issue_order_origin p model core issue :
 memory_pipeline_issue p model core=RoundCoreSuccess issue -> cfg_order_origin core (machine_round_issue_slot issue).
Proof.
 unfold memory_pipeline_issue.
 destruct (memory_cfg_image p (round_core_fetch_pc core)); [|intro H; inversion H; exact I].
 destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))); try discriminate.
 destruct (memory_pipeline_supported m); try discriminate.
 destruct (CacheLRU.cache_hit (round_core_cache core) (round_core_fetch_pc core));
 intro H; inversion H; right; split; simpl; auto; lia.
Qed.
Theorem memory_assemble_order_origins p model state core next retiring retired selected published prepared :
 memory_pipeline_assemble p model state core next retiring retired selected=RoundCoreSuccess (published,prepared) ->
 Forall (cfg_order_origin core) (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))).
Proof.
 unfold memory_pipeline_assemble.
 remember (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>memory_pipeline_issue p model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end) as issued eqn:Hi.
 destruct issued as [issue|reason]; try discriminate.
 assert (Hissue:cfg_order_origin core (machine_round_issue_slot issue)).
 { destruct selected; destruct (machine_round_reuse_index (round_core_slots core));
 try (inversion Hi; exact I). eapply memory_issue_order_origin; eauto. }
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 0 (round_core_slot0 (round_core_slots core))) as [first|reason] eqn:H0; try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 1 (round_core_slot1 (round_core_slots core))) as [second|reason] eqn:H1; try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 2 (round_core_slot2 (round_core_slots core))) as [third|reason] eqn:H2; try discriminate.
 intro H; inversion H; subst prepared published.
 apply cfg_finish_slot_property; [exact I|]. apply cfg_publish_slot_property; [exact Hissue| | |].
 - destruct (machine_round_output_slot first) as [reuse|after] eqn:Ho; [exact I|]. left.
   eapply memory_slot_order_survivor with (index:=0); [reflexivity|exact H0|exact Ho].
 - destruct (machine_round_output_slot second) as [reuse|after] eqn:Ho; [exact I|]. left.
   eapply memory_slot_order_survivor with (index:=1); [reflexivity|exact H1|exact Ho].
 - destruct (machine_round_output_slot third) as [reuse|after] eqn:Ho; [exact I|]. left.
   eapply memory_slot_order_survivor with (index:=2); [reflexivity|exact H2|exact Ho].
Qed.
Theorem memory_prepare_order_origins p parameters state core published prepared :
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 Forall (cfg_order_origin core) (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))).
Proof.
 unfold memory_pipeline_prepare.
 destruct (match cfg_selected_control (memory_pipeline_order_image p) (fst state) core with None=>true | Some index=>
 match nth_error (machine_round_slot_list (round_core_slots core)) index with
 | Some (RoundActive task)=>comparison_retirement_oldest task (round_core_slots core)
 | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (memory_pipeline_retirement p (comparison_round_model (memory_pipeline_order_image p) parameters) state core index) as [[next retired]|]; try discriminate.
   apply memory_assemble_order_origins.
 - apply memory_assemble_order_origins.
Qed.

Theorem memory_prepare_preserves_ordering p parameters state core published prepared :
 cfg_fresh core -> machine_round_ordered core ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 machine_round_ordered (machine_round_prepared_after prepared).
Proof.
 intros Hfresh Hordered Hstep older younger Ho Hy.
 pose proof (memory_prepare_order_origins p parameters state core published prepared Hstep) as Horig.
 rewrite Forall_forall in Horig.
 destruct (Horig _ Ho) as [So|[Ao Po]]; destruct (Horig _ Hy) as [Sy|[Ay Py]].
 - eapply cfg_survivors_ordered; eauto.
 - destruct (cfg_survivor_age_phase core older Hfresh So) as [Aold Pold]. unfold machine_round_tasks_ordered; lia.
 - destruct (cfg_survivor_age_phase core younger Hfresh Sy) as [Ayoung Pyoung]. unfold machine_round_tasks_ordered; lia.
 - unfold machine_round_tasks_ordered; lia.
Qed.
Theorem memory_prepare_ex_serial_unique p parameters state core published prepared :
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_phase_serial_unique RoundEX (machine_round_prepared_after prepared).
Proof.
 intros Hstep first second Hfirst Hsecond Hf Hs.
 pose proof (memory_prepare_order_origins p parameters state core published prepared Hstep) as Horig.
 rewrite Forall_forall in Horig.
 destruct (Horig _ Hfirst) as [Of|[Af Pf]]; [|rewrite Hf in Pf; simpl in Pf; lia].
 destruct (Horig _ Hsecond) as [Os|[As Ps]]; [|rewrite Hs in Ps; simpl in Ps; lia].
 destruct (cfg_survivor_ex_origin core first Of Hf) as [i [before1 [Hi [Ei Ci]]]].
 destruct (cfg_survivor_ex_origin core second Os Hs) as [j [before2 [Hj [Ej Cj]]]].
 unfold machine_round_chosen in Ci,Cj.
 destruct (machine_round_decode_index (round_core_slots core)) as [chosen|]; try discriminate.
 apply Nat.eqb_eq in Ci,Cj; subst i j. rewrite Hi in Hj; inversion Hj; subst before2.
 unfold machine_round_task_serial; congruence.
Qed.
Theorem memory_prepare_mem_serial_unique p parameters state core published prepared :
 cfg_phase_serial_unique RoundEX core ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_phase_serial_unique RoundMEM (machine_round_prepared_after prepared).
Proof.
 intros Hunique Hstep first second Hfirst Hsecond Hf Hs.
 pose proof (memory_prepare_order_origins p parameters state core published prepared Hstep) as Horig.
 rewrite Forall_forall in Horig.
 destruct (Horig _ Hfirst) as [Of|[Af Pf]]; [|rewrite Hf in Pf; simpl in Pf; lia].
 destruct (Horig _ Hsecond) as [Os|[As Ps]]; [|rewrite Hs in Ps; simpl in Ps; lia].
 destruct (cfg_survivor_mem_origin core first Of Hf) as [before1 [Hi [Ei Pi]]].
 destruct (cfg_survivor_mem_origin core second Os Hs) as [before2 [Hj [Ej Pj]]].
 unfold machine_round_task_serial; rewrite Ei,Ej. apply Hunique; auto.
Qed.
Theorem memory_prepare_preserves_pipeline_order p parameters state core published prepared :
 cfg_pipeline_order_invariant core ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_pipeline_order_invariant (machine_round_prepared_after prepared).
Proof.
 intros [Hfresh [Horder [Hex Hmem]]] Hstep. split; [eapply memory_prepare_fresh; eauto|].
 split; [eapply memory_prepare_preserves_ordering; eauto|]. split.
 - eapply memory_prepare_ex_serial_unique; eauto.
 - eapply memory_prepare_mem_serial_unique; eauto.
Qed.
Theorem memory_prefix_pipeline_order p parameters before after :
 clos_refl_trans _ (memory_successful_step p parameters) before after ->
 cfg_pipeline_order_invariant (snd before) -> cfg_pipeline_order_invariant (snd after).
Proof.
 intro Hrun; induction Hrun.
 - intros Hinv. destruct H as [prepared [Hstep Hafter]]. rewrite Hafter.
   eapply memory_prepare_preserves_pipeline_order; eauto.
 - auto.
 - auto.
Qed.
