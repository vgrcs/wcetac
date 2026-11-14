(* SPDX-License-Identifier: BSD-3-Clause
   Freshness preservation for the integrated CFG rounds. This is a structural
   invariant, independent of traversal counts, timing charges and producer origin. *)
From Stdlib Require Import List Bool Arith ZArith Lia Relation_Operators.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineOccurrenceNames
 AssemblyOrderSemantics ComparisonRound CfgRound CfgOccurrenceNames CollectingNormalized.
Import ListNotations.
Set Implicit Arguments.
Definition cfg_slot_below bound slot := match slot with
 | RoundReusable _=>True
 | RoundActive task=>(occurrence_number (round_core_task_occurrence task) < bound)%nat end.
Definition cfg_fresh core := Forall (cfg_slot_below (round_core_next_issue core))
 (machine_round_slot_list (round_core_slots core)).
Lemma cfg_slot_below_mono n m slot : (n <= m)%nat -> cfg_slot_below n slot -> cfg_slot_below m slot.
Proof. destruct slot; simpl; auto; lia. Qed.
Lemma cfg_advance_below model core decode index slot output bound :
 cfg_slot_below bound slot -> machine_round_advance_slot model core decode index slot = RoundCoreSuccess output ->
 cfg_slot_below bound (machine_round_output_slot output).
Proof.
 destruct slot as [reuse|task]; [intros _ H; inversion H; exact I|].
 unfold machine_round_advance_slot. destruct (machine_round_instruction model (round_core_task_occurrence task)); try discriminate.
 destruct (round_core_task_phase task).
 - intros Hb H; inversion H; exact Hb.
 - destruct (machine_round_chosen decode index && machine_round_dependencies_clear model core m);
   intros Hb H; inversion H; exact Hb.
 - destruct (MachineInstructions.machine_eval_concrete (Some (round_core_task_occurrence task)) (round_core_task_operands task) m); try discriminate.
   intros Hb H; inversion H; exact Hb.
 - intros Hb H; inversion H; exact I.
Qed.
Lemma cfg_comparison_stage_below program core decode index task keys output bound :
 cfg_slot_below bound (RoundActive task) ->
 comparison_round_comparison_stage program core decode index task keys = RoundCoreSuccess output ->
 cfg_slot_below bound (machine_round_output_slot output).
Proof.
 unfold comparison_round_comparison_stage. destruct (round_core_task_phase task); try discriminate.
 - intros Hb H; inversion H; exact Hb.
 - destruct (machine_round_chosen decode index && comparison_round_clear program core keys);
   intros Hb H; inversion H; exact Hb.
 - intros Hb H; inversion H; exact Hb.
Qed.
Lemma cfg_base_stage_below program model core decode index task ins output bound :
 cfg_slot_below bound (RoundActive task) ->
 comparison_round_base_stage program model core decode index task ins = RoundCoreSuccess output ->
 cfg_slot_below bound (machine_round_output_slot output).
Proof.
 intro Hb. unfold comparison_round_base_stage.
 destruct (comparison_round_keys (OrderBase ins)); try discriminate.
 destruct (order_comparison ins); [eapply cfg_comparison_stage_below; eauto|].
 destruct (round_core_task_phase task); try (eapply cfg_advance_below; eauto).
 destruct (machine_round_chosen decode index && comparison_round_clear program core l);
 intro H; inversion H; exact Hb.
Qed.
Lemma cfg_other_slot_below program model core decode index slot output bound :
 cfg_slot_below bound slot ->
 comparison_round_other_slot program model core decode index slot = RoundCoreSuccess output ->
 cfg_slot_below bound (machine_round_output_slot output).
Proof.
 intro Hb. unfold comparison_round_other_slot. destruct slot as [reuse|task].
 - intro H; inversion H; exact I.
 - destruct (program (occurrence_address (round_core_task_occurrence task))) as [[ins|condition target]|]; try discriminate.
   + destruct (comparison_round_base_stage program model core decode index task ins) as [out|reason] eqn:Hout; try discriminate.
     destruct (machine_round_output_retirement out); try discriminate.
     intro H; inversion H; subst. eapply cfg_base_stage_below; eauto.
   + destruct (round_core_task_phase task); try discriminate.
     * intro H; inversion H; exact Hb.
     * destruct (BranchFlagDependencies.branch_machine_flags_clear program
       (occurrence_number (round_core_task_occurrence task)) (round_core_slots core)); try discriminate.
       intro H; inversion H; exact Hb.
Qed.
Lemma cfg_branch_stage_below program state core decode index task output bound :
 cfg_slot_below bound (RoundActive task) ->
 cfg_branch_stage program state core decode index task = RoundCoreSuccess output ->
 cfg_slot_below bound (machine_round_output_slot output).
Proof.
 intro Hb. unfold cfg_branch_stage. destruct (round_core_task_phase task); try discriminate.
 - intro H; inversion H; exact Hb.
 - destruct (machine_round_chosen decode index && BranchFlagDependencies.branch_machine_flags_clear program
   (occurrence_number (round_core_task_occurrence task)) (round_core_slots core)); [|intro H; inversion H; exact Hb].
   destruct (BranchControlEffects.branch_decode_effect program (round_core_task_occurrence task) state) as [[captured next]|]; try discriminate.
   intro H; inversion H; exact Hb.
 - intro H; inversion H; exact Hb.
Qed.
Theorem cfg_slot_preserves_freshness program model state core retiring retired index slot output bound :
 cfg_slot_below bound slot -> cfg_slot program model state core retiring retired index slot = RoundCoreSuccess output ->
 cfg_slot_below bound (machine_round_output_slot output).
Proof.
 intro Hb. unfold cfg_slot. destruct (machine_round_chosen retiring index); [intro H; inversion H; exact I|].
 destruct slot as [reuse|task]; [intro H; inversion H; exact I|].
 destruct (cfg_is_branch program task).
 - eapply cfg_branch_stage_below; eauto.
 - eapply cfg_other_slot_below; eauto.
Qed.
Definition cfg_issue_bound core issue := match machine_round_issue_occurrence issue with
 | Some _=>S (round_core_next_issue core) | None=>round_core_next_issue core end.
Lemma cfg_issue_bound_ge core issue : (round_core_next_issue core <= cfg_issue_bound core issue)%nat.
Proof. unfold cfg_issue_bound; destruct (machine_round_issue_occurrence issue); lia. Qed.
Lemma cfg_issue_fresh program model core issue :
 comparison_round_issue program model core = RoundCoreSuccess issue ->
 cfg_slot_below (cfg_issue_bound core issue) (machine_round_issue_slot issue).
Proof.
 unfold comparison_round_issue.
 destruct (program (round_core_fetch_pc core)); [|intro H; inversion H; exact I].
 destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))); try discriminate.
 destruct (comparison_round_fetch_supported o); try discriminate.
 intro H; inversion H; subst. unfold cfg_slot_below,cfg_issue_bound; simpl. lia.
Qed.
Lemma cfg_publish_fresh model core chosen issue first second third retired :
 cfg_slot_below (cfg_issue_bound core issue) (machine_round_issue_slot issue) ->
 cfg_slot_below (cfg_issue_bound core issue) (machine_round_output_slot first) ->
 cfg_slot_below (cfg_issue_bound core issue) (machine_round_output_slot second) ->
 cfg_slot_below (cfg_issue_bound core issue) (machine_round_output_slot third) ->
 cfg_fresh (machine_round_prepared_after (machine_round_publish_preparation model core chosen issue first second third retired)).
Proof.
 intros Hi H0 H1 H2. unfold cfg_fresh.
 cbn [machine_round_publish_preparation machine_round_prepared_after round_core_next_issue round_core_slots machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2].
 change (Forall (cfg_slot_below (cfg_issue_bound core issue))
 [if machine_round_chosen chosen 0 then machine_round_issue_slot issue else machine_round_output_slot first;
  if machine_round_chosen chosen 1 then machine_round_issue_slot issue else machine_round_output_slot second;
  if machine_round_chosen chosen 2 then machine_round_issue_slot issue else machine_round_output_slot third]).
 repeat constructor; destruct (machine_round_chosen chosen _); assumption.
Qed.
Lemma cfg_finish_fresh selected retiring next prepared :
 cfg_fresh (machine_round_prepared_after prepared) ->
 cfg_fresh (machine_round_prepared_after (cfg_control_finish selected retiring next prepared)).
Proof.
 destruct selected as [index|]; [|auto]. unfold cfg_fresh,cfg_control_finish,cfg_flush_slots; simpl.
 intro H; inversion H as [|? ? H0 Htail]; subst.
 inversion Htail as [|? ? H1 Htail2]; subst. inversion Htail2 as [|? ? H2 Htail3]; subst.
 destruct (Nat.eqb index 0), (Nat.eqb index 1), (Nat.eqb index 2); repeat constructor; auto.
Qed.

Theorem cfg_assemble_preserves_freshness program model state core next retiring retired selected published prepared :
 cfg_fresh core ->
 cfg_assemble program model state core next retiring retired selected = RoundCoreSuccess (published,prepared) ->
 cfg_fresh (machine_round_prepared_after prepared).
Proof.
 intros Hfresh. unfold cfg_fresh in Hfresh. rewrite Forall_forall in Hfresh. unfold cfg_assemble.
 remember (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>comparison_round_issue program model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end) as issued eqn:Hi.
 destruct issued as [issue|reason]; try discriminate.
 assert (Hissue:cfg_slot_below (cfg_issue_bound core issue) (machine_round_issue_slot issue)).
 { destruct selected; destruct (machine_round_reuse_index (round_core_slots core));
   try (inversion Hi; exact I). eapply cfg_issue_fresh; eauto. }
 destruct (cfg_slot program model state core retiring retired 0 (round_core_slot0 (round_core_slots core))) as [first|reason] eqn:H0; try discriminate.
 destruct (cfg_slot program model state core retiring retired 1 (round_core_slot1 (round_core_slots core))) as [second|reason] eqn:H1; try discriminate.
 destruct (cfg_slot program model state core retiring retired 2 (round_core_slot2 (round_core_slots core))) as [third|reason] eqn:H2; try discriminate.
 intro H; inversion H; subst prepared published.
 apply cfg_finish_fresh. apply cfg_publish_fresh; auto.
 all: eapply cfg_slot_below_mono; [apply cfg_issue_bound_ge|].
 all: eapply cfg_slot_preserves_freshness; [|eassumption].
 all: apply Hfresh; unfold machine_round_slot_list; simpl; auto.
Qed.
Theorem cfg_prepare_preserves_freshness program parameters state core published prepared :
 cfg_fresh core -> cfg_prepare program parameters state core = RoundCoreSuccess (published,prepared) ->
 cfg_fresh (machine_round_prepared_after prepared).
Proof.
 intro Hfresh. unfold cfg_prepare.
 destruct (match cfg_selected_control program state core with None=>true | Some index=>
  match nth_error (machine_round_slot_list (round_core_slots core)) index with
  | Some (RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)
  | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[next retired]|]; try discriminate.
   eapply cfg_assemble_preserves_freshness; eauto.
 - eapply cfg_assemble_preserves_freshness; eauto.
Qed.
Theorem cfg_initial_freshness model file entry : cfg_fresh (machine_round_initial model file entry).
Proof. repeat constructor. Qed.
Theorem cfg_fresh_names core : cfg_fresh core <->
 (forall n, In n (round_live_names core) -> (n < round_core_next_issue core)%nat).
Proof.
 unfold cfg_fresh,round_live_names. rewrite Forall_forall. split.
 - intros H n Hin. apply in_flat_map in Hin as [slot [Hin Hname]].
   destruct slot as [reuse|task]; simpl in Hname; [contradiction|].
   destruct Hname as [<-|[]]. exact (H _ Hin).
 - intros H slot Hin. destruct slot as [reuse|task]; [exact I|].
   apply H. apply in_flat_map. exists (RoundActive task); simpl; auto.
Qed.

Theorem cfg_rename_preserves_freshness f core :
 round_name_order f core -> cfg_fresh core -> cfg_fresh (round_rename_core f core).
Proof.
 intros Ho Hfresh. unfold cfg_fresh in *. rewrite Forall_forall in *.
 cbn [round_rename_core round_core_slots round_core_next_issue]. rewrite cfg_rename_slot_list.
 intros slot Hin. apply in_map_iff in Hin as [original [<- Hin]].
 destruct original as [reuse|task]; [exact I|].
 unfold cfg_slot_below; cbn [round_rename_slot round_rename_task round_core_task_occurrence MachineOwnership.rename_occurrence occurrence_number].
 apply Ho; [now apply cfg_live_name|now left|exact (Hfresh _ Hin)].
Qed.
Theorem cfg_normalize_preserves_freshness core :
 cfg_fresh core -> cfg_fresh (round_normalize_names core).
Proof. apply cfg_rename_preserves_freshness. apply round_canonical_order. Qed.

(* This relation records successful machine steps only. Its prefix invariant
   does not assert that nonterminal states can always take such a step. *)
Definition cfg_successful_step program parameters
 (before after:order_state * machine_round_core) :=
 exists prepared,
 cfg_prepare program parameters (fst before) (snd before) = RoundCoreSuccess (fst after,prepared) /\
 snd after = machine_round_prepared_after prepared.
Theorem cfg_successful_step_preserves_freshness program parameters before after :
 cfg_fresh (snd before) -> cfg_successful_step program parameters before after -> cfg_fresh (snd after).
Proof.
 intros Hfresh [prepared [Hstep ->]]. eapply cfg_prepare_preserves_freshness; eauto.
Qed.
Theorem cfg_prefix_preserves_freshness program parameters before after :
 clos_refl_trans _ (cfg_successful_step program parameters) before after ->
 cfg_fresh (snd before) -> cfg_fresh (snd after).
Proof.
 intro Hprefix. induction Hprefix.
 - intro Hfresh. eapply cfg_successful_step_preserves_freshness; eauto.
 - auto.
 - auto.
Qed.
Corollary cfg_prefix_names_bounded program parameters initial_state model file entry state core :
 clos_refl_trans _ (cfg_successful_step program parameters)
 (initial_state,machine_round_initial model file entry) (state,core) ->
 forall n, In n (round_live_names core) -> (n < round_core_next_issue core)%nat.
Proof.
 intro Hprefix. apply cfg_fresh_names.
 exact (@cfg_prefix_preserves_freshness program parameters _ _ Hprefix (cfg_initial_freshness model file entry)).
Qed.
Corollary cfg_prefix_normalization_correspondence program parameters initial_state model file entry state core :
 clos_refl_trans _ (cfg_successful_step program parameters)
 (initial_state,machine_round_initial model file entry) (state,core) ->
 let extended := MachineOccurrenceArbitration.round_extend_names (round_canonical_names core) (round_core_next_issue core) in
 cfg_prepare program parameters state (round_normalize_names core) =
 MachineOccurrenceArbitration.round_result_map
 (fun result=>(fst result,MachineOccurrenceTransition.round_rename_prepared extended (snd result)))
 (cfg_prepare program parameters state core).
Proof.
 intro Hprefix. apply cfg_normalize_prepare.
 eapply cfg_prefix_names_bounded; exact Hprefix.
Qed.
