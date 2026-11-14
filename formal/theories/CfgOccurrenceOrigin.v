(* SPDX-License-Identifier: BSD-3-Clause
   Live occurrences come from surviving input tasks or the single fresh fetch.
   The identity invariant concerns immutable addresses, not monotone CFG PCs. *)
From Stdlib Require Import List Bool Arith ZArith Lia Relation_Operators.
From WcetProof Require Import RegisterIdentity MachineRoundCore AssemblyOrderSemantics
 ComparisonRound CfgRound CfgFreshness CfgResourceSeparation BranchFlagDependencies.
Import ListNotations.
Definition cfg_occurrence_origin core slot := match slot with
 | RoundReusable _=>True
 | RoundActive task=>In (round_core_task_occurrence task) (branch_pending_occurrences (round_core_slots core)) \/
 (occurrence_number (round_core_task_occurrence task)=round_core_next_issue core /\
 occurrence_address (round_core_task_occurrence task)=round_core_fetch_pc core) end.
Lemma cfg_slot_occurrence_origin program model state core retiring retired index slot output :
 In slot (machine_round_slot_list (round_core_slots core)) ->
 cfg_slot program model state core retiring retired index slot=RoundCoreSuccess output ->
 cfg_occurrence_origin core (machine_round_output_slot output).
Proof.
 intros Hin Hstep. destruct (machine_round_output_slot output) as [reuse|after] eqn:Ho; [exact I|].
 destruct (cfg_slot_active_shape program model state core retiring retired index slot output after Hstep Ho)
 as [before [-> [Hocc _]]]. left. rewrite Hocc. apply branch_pending_active; exact Hin.
Qed.
Lemma cfg_issue_occurrence_origin program model core issue :
 comparison_round_issue program model core=RoundCoreSuccess issue ->
 cfg_occurrence_origin core (machine_round_issue_slot issue).
Proof.
 unfold comparison_round_issue.
 destruct (program (round_core_fetch_pc core)); [|intro H; inversion H; exact I].
 destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))); try discriminate.
 destruct (comparison_round_fetch_supported o); try discriminate.
 intro H; inversion H; right; split; reflexivity.
Qed.
Lemma cfg_publish_slot_property (P:machine_round_slot->Prop) model core chosen issue first second third retired :
 P (machine_round_issue_slot issue) -> P (machine_round_output_slot first) ->
 P (machine_round_output_slot second) -> P (machine_round_output_slot third) ->
 Forall P (machine_round_slot_list (round_core_slots (machine_round_prepared_after
 (machine_round_publish_preparation model core chosen issue first second third retired)))).
Proof.
 intros Hi H0 H1 H2. cbn [machine_round_publish_preparation machine_round_prepared_after
 round_core_slots machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2].
 constructor; [destruct (machine_round_chosen chosen 0); assumption|].
 constructor; [destruct (machine_round_chosen chosen 1); assumption|].
 constructor; [destruct (machine_round_chosen chosen 2); assumption|constructor].
Qed.
Lemma cfg_finish_slot_property (P:machine_round_slot->Prop) selected retiring next prepared :
 P (RoundReusable RoundReady) ->
 Forall P (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) ->
 Forall P (machine_round_slot_list (round_core_slots (machine_round_prepared_after
 (cfg_control_finish selected retiring next prepared)))).
Proof.
 intros Hready. destruct selected as [index|]; [|auto]. unfold cfg_control_finish,cfg_flush_slots; simpl.
 intro H; inversion H as [|? ? H0 Htail]; subst.
 inversion Htail as [|? ? H1 Htail2]; subst. inversion Htail2 as [|? ? H2 Htail3]; subst.
 destruct (Nat.eqb index 0), (Nat.eqb index 1), (Nat.eqb index 2); repeat constructor; auto.
Qed.
Theorem cfg_assemble_slot_property (P:machine_round_slot->Prop) program model state core next retiring retired selected published prepared :
 P (RoundReusable RoundReady) ->
 (forall issue, comparison_round_issue program model core=RoundCoreSuccess issue -> P (machine_round_issue_slot issue)) ->
 (forall index slot output, In slot (machine_round_slot_list (round_core_slots core)) ->
 cfg_slot program model state core retiring retired index slot=RoundCoreSuccess output -> P (machine_round_output_slot output)) ->
 cfg_assemble program model state core next retiring retired selected=RoundCoreSuccess (published,prepared) ->
 Forall P (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))).
Proof.
 intros Hready Hfresh Hslot. unfold cfg_assemble.
 remember (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>comparison_round_issue program model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end) as issued eqn:Hi.
 destruct issued as [issue|reason]; try discriminate.
 assert (Hissue:P (machine_round_issue_slot issue)).
 { destruct selected; destruct (machine_round_reuse_index (round_core_slots core));
 try (inversion Hi; exact Hready). apply Hfresh; auto. }
 destruct (cfg_slot program model state core retiring retired 0 (round_core_slot0 (round_core_slots core))) as [first|reason] eqn:H0; try discriminate.
 destruct (cfg_slot program model state core retiring retired 1 (round_core_slot1 (round_core_slots core))) as [second|reason] eqn:H1; try discriminate.
 destruct (cfg_slot program model state core retiring retired 2 (round_core_slot2 (round_core_slots core))) as [third|reason] eqn:H2; try discriminate.
 intro H; inversion H; subst prepared published.
 apply cfg_finish_slot_property; auto. apply cfg_publish_slot_property; auto.
 all: eapply Hslot; [|eassumption].
 all: unfold machine_round_slot_list; simpl; auto.
Qed.
Theorem cfg_prepare_occurrence_origins program parameters state core published prepared :
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 Forall (cfg_occurrence_origin core) (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))).
Proof.
 unfold cfg_prepare.
 destruct (match cfg_selected_control program state core with None=>true | Some index=>
 match nth_error (machine_round_slot_list (round_core_slots core)) index with
 | Some (RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)
 | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[next retired]|]; try discriminate.
   eapply cfg_assemble_slot_property; [exact I|apply cfg_issue_occurrence_origin|apply cfg_slot_occurrence_origin].
 - eapply cfg_assemble_slot_property; [exact I|apply cfg_issue_occurrence_origin|apply cfg_slot_occurrence_origin].
Qed.
Definition cfg_identity_coherent core := forall first second,
 In first (branch_pending_occurrences (round_core_slots core)) ->
 In second (branch_pending_occurrences (round_core_slots core)) ->
 occurrence_number first=occurrence_number second -> occurrence_address first=occurrence_address second.
Lemma cfg_pending_fresh core occurrence : cfg_fresh core ->
 In occurrence (branch_pending_occurrences (round_core_slots core)) ->
 (occurrence_number occurrence<round_core_next_issue core)%nat.
Proof.
 intros Hfresh Hin. unfold branch_pending_occurrences in Hin.
 apply in_flat_map in Hin as [slot [Hin Hocc]]. destruct slot as [reuse|task]; simpl in Hocc; [contradiction|].
 destruct Hocc as [<-|[]]. unfold cfg_fresh in Hfresh. rewrite Forall_forall in Hfresh. exact (Hfresh _ Hin).
Qed.
Lemma cfg_pending_origins core after occurrence :
 Forall (cfg_occurrence_origin core) (machine_round_slot_list (round_core_slots after)) ->
 In occurrence (branch_pending_occurrences (round_core_slots after)) ->
 In occurrence (branch_pending_occurrences (round_core_slots core)) \/
 (occurrence_number occurrence=round_core_next_issue core /\ occurrence_address occurrence=round_core_fetch_pc core).
Proof.
 intros Horig Hin. unfold branch_pending_occurrences in Hin.
 apply in_flat_map in Hin as [slot [Hin Hocc]]. destruct slot as [reuse|task]; simpl in Hocc; [contradiction|].
 destruct Hocc as [<-|[]]. rewrite Forall_forall in Horig. exact (Horig _ Hin).
Qed.
Theorem cfg_prepare_preserves_identity program parameters state core published prepared :
 cfg_fresh core -> cfg_identity_coherent core ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_identity_coherent (machine_round_prepared_after prepared).
Proof.
 intros Hfresh Hid Hstep first second Hfirst Hsecond Heq.
 pose proof (cfg_prepare_occurrence_origins program parameters state core published prepared Hstep) as Ho.
 destruct (cfg_pending_origins core _ first Ho Hfirst) as [Hf|[Hfn Hfa]];
 destruct (cfg_pending_origins core _ second Ho Hsecond) as [Hs|[Hsn Hsa]].
 - eapply Hid; eauto.
 - pose proof (cfg_pending_fresh core first Hfresh Hf); lia.
 - pose proof (cfg_pending_fresh core second Hfresh Hs); lia.
 - congruence.
Qed.
Theorem cfg_initial_identity model file entry : cfg_identity_coherent (machine_round_initial model file entry).
Proof. intros first second H; contradiction. Qed.
Theorem cfg_prepare_preserves_branch_gate program parameters state core published prepared selected :
 cfg_fresh core -> (selected<round_core_next_issue core)%nat ->
 branch_machine_flags_clear program selected (round_core_slots core)=true ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 branch_machine_flags_clear program selected (round_core_slots (machine_round_prepared_after prepared))=true.
Proof.
 intros Hfresh Hselected Hclear Hstep. unfold branch_machine_flags_clear,branch_flags_clear in *.
 rewrite forallb_forall in *. intros occurrence Hin.
 destruct (cfg_pending_origins core _ occurrence (cfg_prepare_occurrence_origins program parameters state core published prepared Hstep) Hin)
 as [Hold|[Hnew Haddress]]; [apply Hclear; exact Hold|].
 unfold branch_flag_clear_one; rewrite Hnew.
 assert (E:(round_core_next_issue core <? selected)%nat=false) by (apply Nat.ltb_ge; lia).
 rewrite E; reflexivity.
Qed.
