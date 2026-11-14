(* SPDX-License-Identifier: BSD-3-Clause
   Resource separation for base instructions in the unified CFG rounds.
   Branch flag lifetime remains a separate obligation: branch decode uses its
   older-writer gate, not the base-instruction shared resource guard. *)
From Stdlib Require Import List Bool Arith ZArith.
From WcetProof Require Import RegisterIdentity MachineInstructions AssemblyOrderSemantics
 MachineRoundCore MachineRoundOrdering MachineOperandInvariant ComparisonRound CfgRound CfgOperandProtection.
Import ListNotations.
Definition cfg_active_shape before after :=
 round_core_task_occurrence after=round_core_task_occurrence before /\
 (round_core_task_phase after=RoundEX -> round_core_task_phase before=RoundDI) /\
 (round_core_task_phase after=RoundMEM -> round_core_task_phase before=RoundEX) /\
 (round_core_task_phase after=RoundMEM -> round_core_task_operands after=round_core_task_operands before).
Lemma cfg_numeric_active_shape model core decode index before output after :
 machine_round_advance_slot model core decode index (RoundActive before)=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after -> cfg_active_shape before after.
Proof.
 intros H Ho. destruct (machine_round_advance_active_shape model core decode index before output after H Ho) as [He Hp].
 assert (Hoperands:round_core_task_phase after=RoundMEM ->
   round_core_task_operands after=round_core_task_operands before).
 { intro Hmem. destruct (machine_round_advance_mem_source model core decode index before output after H Ho Hmem)
   as [ins [results [_ [_ [_ ->]]]]]. reflexivity. }
 split; [exact He|]. destruct (round_core_task_phase before); intuition congruence.
Qed.
Ltac cfg_shape_result :=
 intros H Ho; inversion H; subst; simpl in Ho; inversion Ho; subst;
 unfold cfg_active_shape; simpl; repeat split; congruence.
Lemma cfg_comparison_active_shape program core decode index before keys output after :
 comparison_round_comparison_stage program core decode index before keys=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after -> cfg_active_shape before after.
Proof.
 unfold comparison_round_comparison_stage. destruct (round_core_task_phase before) eqn:Hp; try discriminate.
 - cfg_shape_result.
 - destruct (machine_round_chosen decode index && comparison_round_clear program core keys); cfg_shape_result.
 - cfg_shape_result.
Qed.
Lemma cfg_base_active_shape program model core decode index before base output after :
 comparison_round_base_stage program model core decode index before base=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after -> cfg_active_shape before after.
Proof.
 unfold comparison_round_base_stage. destruct (comparison_round_keys (OrderBase base)); try discriminate.
 destruct (order_comparison base); [apply cfg_comparison_active_shape|].
 destruct (round_core_task_phase before) eqn:Hp; try apply cfg_numeric_active_shape.
 destruct (machine_round_chosen decode index && comparison_round_clear program core l); cfg_shape_result.
Qed.
Lemma cfg_branch_active_shape program state core decode index before output after :
 cfg_branch_stage program state core decode index before=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after -> cfg_active_shape before after.
Proof.
 unfold cfg_branch_stage. destruct (round_core_task_phase before) eqn:Hp; try discriminate.
 - cfg_shape_result.
 - destruct (machine_round_chosen decode index && BranchFlagDependencies.branch_machine_flags_clear program
   (occurrence_number (round_core_task_occurrence before)) (round_core_slots core)).
   + destruct (BranchControlEffects.branch_decode_effect program (round_core_task_occurrence before) state) as [[captured next]|]; try discriminate.
     cfg_shape_result.
   + cfg_shape_result.
 - cfg_shape_result.
Qed.
Lemma cfg_other_active_shape program model core decode index before output after :
 comparison_round_other_slot program model core decode index (RoundActive before)=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after -> cfg_active_shape before after.
Proof.
 unfold comparison_round_other_slot.
 destruct (program (occurrence_address (round_core_task_occurrence before))) as [[base|condition target]|]; try discriminate.
 - destruct (comparison_round_base_stage program model core decode index before base) as [out|reason] eqn:Hs; try discriminate.
   destruct (machine_round_output_retirement out); try discriminate.
   intro H; inversion H; subst. eapply cfg_base_active_shape; eauto.
 - destruct (round_core_task_phase before) eqn:Hp; try discriminate.
   + cfg_shape_result.
   + destruct (BranchFlagDependencies.branch_machine_flags_clear program
     (occurrence_number (round_core_task_occurrence before)) (round_core_slots core)); try discriminate.
     cfg_shape_result.
Qed.
Lemma cfg_slot_active_shape program model state core retiring retired index slot output after :
 cfg_slot program model state core retiring retired index slot=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after ->
 exists before, slot=RoundActive before /\ cfg_active_shape before after.
Proof.
 unfold cfg_slot. destruct (machine_round_chosen retiring index); [intro H; inversion H; discriminate|].
 destruct slot as [reuse|before]; [intro H; inversion H; discriminate|].
 destruct (cfg_is_branch program before).
 - intros H Ho; exists before; split; [reflexivity|]. eapply cfg_branch_active_shape; eauto.
 - intros H Ho; exists before; split; [reflexivity|]. eapply cfg_other_active_shape; eauto.
Qed.

(* Post-round late stages come from actual input slots. New fetches cannot
   supply EX/MEM tasks. Base EX additionally carries its checked decode guard. *)
Definition cfg_resource_origin program core slot := match slot with
 | RoundReusable _=>True
 | RoundActive after=>
 (round_core_task_phase after=RoundEX \/ round_core_task_phase after=RoundMEM) ->
 exists before,
 In (RoundActive before) (machine_round_slot_list (round_core_slots core)) /\
 cfg_active_shape before after /\
 (forall base keys, round_core_task_phase after=RoundEX ->
 program (occurrence_address (round_core_task_occurrence after))=Some (OrderBase base) ->
 comparison_round_keys (OrderBase base)=Some keys -> comparison_round_clear program core keys=true /\
 round_core_task_operands after=machine_round_capture core (round_core_task_occurrence after))
 end.
Lemma cfg_slot_resource_origin program parameters state core retiring retired index slot output :
 In slot (machine_round_slot_list (round_core_slots core)) ->
 cfg_slot program (comparison_round_model program parameters) state core retiring retired index slot=RoundCoreSuccess output ->
 cfg_resource_origin program core (machine_round_output_slot output).
Proof.
 intros Hin Hstep. destruct (machine_round_output_slot output) as [reuse|after] eqn:Ho; [exact I|].
 intros Hlate. destruct (cfg_slot_active_shape program _ state core retiring retired index slot output after Hstep Ho)
 as [before [-> Hshape]]. exists before; split; [exact Hin|]. split; [exact Hshape|].
 intros base keys Hex Hlookup Hkeys. destruct Hshape as [Hocc [Hdi [Hmem Hoperands]]].
 rewrite Hocc in Hlookup.
 destruct (cfg_slot_base_decode_source program parameters state core retiring retired index before base output after
 Hlookup (Hdi Hex) Hstep Ho Hex) as [actual [Ha [Hclear Hdecoded]]].
 rewrite Hkeys in Ha; inversion Ha; subst actual. split; [exact Hclear|].
 rewrite Hdecoded; reflexivity.
Qed.
Lemma cfg_issue_resource_origin program model core issue :
 comparison_round_issue program model core=RoundCoreSuccess issue ->
 cfg_resource_origin program core (machine_round_issue_slot issue).
Proof.
 unfold comparison_round_issue.
 destruct (program (round_core_fetch_pc core)); [|intro H; inversion H; exact I].
 destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))); try discriminate.
 destruct (comparison_round_fetch_supported o); try discriminate.
 destruct (CacheLRU.cache_hit (round_core_cache core) (round_core_fetch_pc core));
 intro H; inversion H; intros [Hex|Hmem]; discriminate.
Qed.
Lemma cfg_publish_resource_origin program model core chosen issue first second third retired :
 cfg_resource_origin program core (machine_round_issue_slot issue) ->
 cfg_resource_origin program core (machine_round_output_slot first) ->
 cfg_resource_origin program core (machine_round_output_slot second) ->
 cfg_resource_origin program core (machine_round_output_slot third) ->
 Forall (cfg_resource_origin program core) (machine_round_slot_list (round_core_slots
 (machine_round_prepared_after (machine_round_publish_preparation model core chosen issue first second third retired)))).
Proof.
 intros Hi H0 H1 H2.
 cbn [machine_round_publish_preparation machine_round_prepared_after round_core_slots machine_round_slot_list
 round_core_slot0 round_core_slot1 round_core_slot2].
 constructor; [destruct (machine_round_chosen chosen 0); assumption|].
 constructor; [destruct (machine_round_chosen chosen 1); assumption|].
 constructor; [destruct (machine_round_chosen chosen 2); assumption|constructor].
Qed.
Lemma cfg_finish_resource_origin program core selected retiring next prepared :
 Forall (cfg_resource_origin program core) (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) ->
 Forall (cfg_resource_origin program core) (machine_round_slot_list (round_core_slots
 (machine_round_prepared_after (cfg_control_finish selected retiring next prepared)))).
Proof.
 destruct selected as [index|]; [|auto]. unfold cfg_control_finish,cfg_flush_slots; simpl.
 intro H; inversion H as [|? ? H0 Htail]; subst.
 inversion Htail as [|? ? H1 Htail2]; subst. inversion Htail2 as [|? ? H2 Htail3]; subst.
 destruct (Nat.eqb index 0), (Nat.eqb index 1), (Nat.eqb index 2); repeat constructor; auto.
Qed.
Theorem cfg_assemble_resource_origins program parameters state core next retiring retired selected published prepared :
 cfg_assemble program (comparison_round_model program parameters) state core next retiring retired selected=RoundCoreSuccess (published,prepared) ->
 Forall (cfg_resource_origin program core) (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))).
Proof.
 unfold cfg_assemble.
 remember (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>comparison_round_issue program (comparison_round_model program parameters) core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end) as issued eqn:Hi.
 destruct issued as [issue|reason]; try discriminate.
 assert (Hissue:cfg_resource_origin program core (machine_round_issue_slot issue)).
 { destruct selected; destruct (machine_round_reuse_index (round_core_slots core));
   try (inversion Hi; exact I). eapply cfg_issue_resource_origin; eauto. }
 destruct (cfg_slot program (comparison_round_model program parameters) state core retiring retired 0 (round_core_slot0 (round_core_slots core))) as [first|reason] eqn:H0; try discriminate.
 destruct (cfg_slot program (comparison_round_model program parameters) state core retiring retired 1 (round_core_slot1 (round_core_slots core))) as [second|reason] eqn:H1; try discriminate.
 destruct (cfg_slot program (comparison_round_model program parameters) state core retiring retired 2 (round_core_slot2 (round_core_slots core))) as [third|reason] eqn:H2; try discriminate.
 intro H; inversion H; subst prepared published.
 apply cfg_finish_resource_origin. apply cfg_publish_resource_origin; auto.
 all: eapply cfg_slot_resource_origin; [|eassumption].
 all: unfold machine_round_slot_list; simpl; auto.
Qed.
Theorem cfg_prepare_resource_origins program parameters state core published prepared :
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 Forall (cfg_resource_origin program core) (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))).
Proof.
 unfold cfg_prepare.
 destruct (match cfg_selected_control program state core with None=>true | Some index=>
 match nth_error (machine_round_slot_list (round_core_slots core)) index with
 | Some (RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)
 | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[next retired]|]; try discriminate.
   apply cfg_assemble_resource_origins.
 - apply cfg_assemble_resource_origins.
Qed.
Definition cfg_base_resources_separated program core := forall executing pending base ins keys occupied,
 In (RoundActive executing) (machine_round_slot_list (round_core_slots core)) ->
 In (RoundActive pending) (machine_round_slot_list (round_core_slots core)) ->
 round_core_task_phase executing=RoundEX -> round_core_task_phase pending=RoundMEM ->
 program (occurrence_address (round_core_task_occurrence executing))=Some (OrderBase base) ->
 program (occurrence_address (round_core_task_occurrence pending))=Some ins ->
 comparison_round_keys (OrderBase base)=Some keys -> comparison_round_keys ins=Some occupied ->
 forall key, In key keys -> ~In key occupied.
Theorem cfg_prepare_establishes_resource_separation program parameters state core published prepared :
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_base_resources_separated program (machine_round_prepared_after prepared).
Proof.
 intro Hstep. pose proof (cfg_prepare_resource_origins program parameters state core published prepared Hstep) as Horig.
 rewrite Forall_forall in Horig.
 intros executing pending base ins keys occupied Hexin Hmemin Hex Hmem Hbase Hins Hkeys Hoccupied key Hin Hshared.
 destruct (Horig (RoundActive executing) Hexin (or_introl Hex)) as [before [Hbefore [Hshape Hclear]]].
 destruct (Horig (RoundActive pending) Hmemin (or_intror Hmem)) as [older [Holder [[Hocc [_ [Hphase _]]] _]]].
 rewrite Hocc in Hins.
 eapply (@comparison_round_clear_excludes program core keys (RoundActive older) occupied key
 (proj1 (Hclear base keys Hex Hbase Hkeys)) Holder); eauto.
 unfold comparison_round_reservations. rewrite (Hphase Hmem),Hins,Hoccupied; reflexivity.
Qed.
Theorem cfg_initial_resource_separation program model file entry :
 cfg_base_resources_separated program (machine_round_initial model file entry).
Proof. intros executing pending base ins keys occupied Hin; simpl in Hin; intuition discriminate. Qed.
From Stdlib Require Import Relation_Operators.
From WcetProof Require Import CfgFreshness.
Theorem cfg_prefix_resource_separation program parameters before after :
 clos_refl_trans _ (cfg_successful_step program parameters) before after ->
 cfg_base_resources_separated program (snd before) -> cfg_base_resources_separated program (snd after).
Proof.
 intro Hrun; induction Hrun.
 - intros _. destruct H as [prepared [Hstep Hafter]]. rewrite Hafter.
   eapply cfg_prepare_establishes_resource_separation; eauto.
 - auto.
 - auto.
Qed.
Lemma cfg_order_untracked_frame program state next ins key :
 program (order_pc state)=Some ins -> comparison_round_keys ins=None ->
 order_next program state=Some next ->
 AssemblyValueSemantics.loop_registers (order_core next) key=
 AssemblyValueSemantics.loop_registers (order_core state) key.
Proof.
 intros Hlookup Hkeys Hnext. unfold order_next in Hnext; rewrite Hlookup in Hnext.
 destruct ins as [base|condition target]; [|discriminate].
 destruct base; cbn [comparison_round_keys order_comparison comparison_round_numeric] in Hkeys;
 cbn [AssemblyValueSemantics.loop_next order_after order_comparison] in Hnext;
 try (inversion Hnext; reflexivity).
 all: try (destruct (AssemblyValueSemantics.loop_regular destination && AssemblyValueSemantics.loop_regular source); discriminate).
 all: destruct (AssemblyValueSemantics.loop_regular source); discriminate.
Qed.
Lemma cfg_retirement_separated_frame program parameters state core index next retired executing base keys key :
 (forall k,(k<15)%nat -> round_core_registers core k=AssemblyValueSemantics.loop_registers (order_core state) k) ->
 cfg_base_resources_separated program core ->
 In (RoundActive executing) (machine_round_slot_list (round_core_slots core)) ->
 round_core_task_phase executing=RoundEX ->
 program (occurrence_address (round_core_task_occurrence executing))=Some (OrderBase base) ->
 comparison_round_keys (OrderBase base)=Some keys -> In key keys -> (key<15)%nat ->
 cfg_retirement program (comparison_round_model program parameters) state core index=Some (next,retired) ->
 machine_round_retired_registers retired key=round_core_registers core key.
Proof.
 intros Hcoherent Hsep Hexin Hex Hbase Hkeys Hkey Hgp Hr.
 destruct (cfg_retirement_source program _ state core index next retired Hr) as [pending [Hslot [Hmem Hpc]]].
 pose proof (@cfg_retirement_architectural program _ state core index next retired Hr) as Hnext.
 assert (Hlookup:exists ins, program (order_pc state)=Some ins).
 { unfold order_step,order_next in Hnext. destruct (program (order_pc state)); [eauto|discriminate]. }
 destruct Hlookup as [ins Hlookup].
 rewrite (@CfgCollectingSound.cfg_retirement_gp_coherent program _ state core index next retired Hcoherent Hr key Hgp), Hcoherent by exact Hgp.
 destruct (comparison_round_keys ins) as [occupied|] eqn:Hoccupied.
 - eapply cfg_order_dependency_frame; eauto.
   eapply (Hsep executing pending base ins keys occupied); eauto.
   + eapply nth_error_In; exact Hslot.
   + rewrite <- Hpc; exact Hlookup.
 - eapply cfg_order_untracked_frame; eauto.
Qed.
Theorem cfg_prepare_ex_operand_frame program parameters state core published prepared executing base keys key :
 (forall k,(k<15)%nat -> round_core_registers core k=AssemblyValueSemantics.loop_registers (order_core state) k) ->
 cfg_base_resources_separated program core ->
 In (RoundActive executing) (machine_round_slot_list (round_core_slots core)) ->
 round_core_task_phase executing=RoundEX ->
 program (occurrence_address (round_core_task_occurrence executing))=Some (OrderBase base) ->
 comparison_round_keys (OrderBase base)=Some keys -> In key keys -> (key<15)%nat ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 round_core_registers (machine_round_prepared_after prepared) key=round_core_registers core key.
Proof.
 intros Hcoherent Hsep Hexin Hex Hbase Hkeys Hkey Hgp. unfold cfg_prepare.
 destruct (match cfg_selected_control program state core with None=>true | Some index=>
 match nth_error (machine_round_slot_list (round_core_slots core)) index with
 | Some (RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)
 | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[next retired]|] eqn:Hr; try discriminate.
   intro H. rewrite (@CfgCollectingSound.cfg_assemble_registers program _ state core next (Some index) (Some retired) _ published prepared H).
   eapply cfg_retirement_separated_frame; eauto.
 - intro H. rewrite (@CfgCollectingSound.cfg_assemble_registers program _ state core state None None _ published prepared H). reflexivity.
Qed.
Definition cfg_base_operands_current program core := forall task base keys,
 In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
 (round_core_task_phase task=RoundEX \/ round_core_task_phase task=RoundMEM) ->
 program (occurrence_address (round_core_task_occurrence task))=Some (OrderBase base) ->
 comparison_round_keys (OrderBase base)=Some keys ->
 forall key, In key keys -> (key<15)%nat ->
 round_core_task_operands task key=round_core_registers core key.
Theorem cfg_prepare_preserves_base_operands program parameters state core published prepared :
 (forall k,(k<15)%nat -> round_core_registers core k=AssemblyValueSemantics.loop_registers (order_core state) k) ->
 cfg_base_resources_separated program core -> cfg_base_operands_current program core ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_base_operands_current program (machine_round_prepared_after prepared).
Proof.
 intros Hcoherent Hsep Hcurrent Hstep task base keys Hin Hlate Hbase Hkeys key Hkey Hgp.
 pose proof (cfg_prepare_resource_origins program parameters state core published prepared Hstep) as Horig.
 rewrite Forall_forall in Horig.
 destruct (Horig (RoundActive task) Hin Hlate) as [before [Hbefore [[Hocc [Hdi [Hmem Hoperands]]] Hdecode]]].
 destruct Hlate as [Hex|Hmemtask].
 - destruct (Hdecode base keys Hex Hbase Hkeys) as [Hclear Hcapture]. rewrite Hcapture.
   eapply cfg_capture_after_simultaneous_retirement; eauto.
 - rewrite (Hoperands Hmemtask).
   assert (Hbasebefore:program (occurrence_address (round_core_task_occurrence before))=Some (OrderBase base)).
   { rewrite <- Hocc; exact Hbase. }
   rewrite (Hcurrent before base keys Hbefore (or_introl (Hmem Hmemtask)) Hbasebefore Hkeys key Hkey Hgp).
   symmetry. eapply cfg_prepare_ex_operand_frame; eauto.
Qed.
Theorem cfg_initial_base_operands program model file entry :
 cfg_base_operands_current program (machine_round_initial model file entry).
Proof. intros task base keys Hin; simpl in Hin; intuition discriminate. Qed.
Definition cfg_base_operand_invariant program (s:order_state * machine_round_core) :=
 (forall k,(k<15)%nat -> round_core_registers (snd s) k=AssemblyValueSemantics.loop_registers (order_core (fst s)) k) /\
 cfg_base_resources_separated program (snd s) /\ cfg_base_operands_current program (snd s).
Theorem cfg_step_preserves_base_operand_invariant program parameters before after :
 cfg_base_operand_invariant program before -> cfg_successful_step program parameters before after ->
 cfg_base_operand_invariant program after.
Proof.
 intros [Hcoherent [Hsep Hcurrent]] [prepared [Hstep Hafter]]. unfold cfg_base_operand_invariant.
 rewrite Hafter. split.
 - eapply CfgCollectingSound.cfg_prepare_preserves_gp_coherence; eauto.
 - split; [eapply cfg_prepare_establishes_resource_separation|eapply cfg_prepare_preserves_base_operands]; eauto.
Qed.
Theorem cfg_prefix_base_operand_invariant program parameters before after :
 clos_refl_trans _ (cfg_successful_step program parameters) before after ->
 cfg_base_operand_invariant program before -> cfg_base_operand_invariant program after.
Proof.
 intro Hrun; induction Hrun.
 - intro Hinv; eapply cfg_step_preserves_base_operand_invariant; eauto.
 - auto.
 - auto.
Qed.
Theorem cfg_initialized_base_operand_invariant program model file entry zero signed unsigned :
 cfg_base_operand_invariant program
 (OrderState (AssemblyValueSemantics.LoopState entry file zero) signed unsigned,
 machine_round_initial model file entry).
Proof. split; [reflexivity|split; [apply cfg_initial_resource_separation|apply cfg_initial_base_operands]]. Qed.
Theorem cfg_comparison_progress_from_operands program state core index task base r k :
 (forall key,(key<15)%nat -> round_core_registers core key=AssemblyValueSemantics.loop_registers (order_core state) key) ->
 cfg_base_operands_current program core ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 program (occurrence_address (round_core_task_occurrence task))=Some (OrderBase base) ->
 order_comparison base=Some (r,k) -> AssemblyValueSemantics.loop_regular r=true ->
 order_pc state=occurrence_address (round_core_task_occurrence task) ->
 (forall other,In other (BranchFlagDependencies.branch_pending_occurrences (round_core_slots core)) ->
 (occurrence_number (round_core_task_occurrence task)<=occurrence_number other)%nat) ->
 exists next after event, MachineComparisonCommit.machine_comparison_commit program state core index=Some (next,after,event).
Proof.
 intros Hcoherent Hoperands Hslot Hmem Hlookup Hcmp Hregular Hpc Holder.
 apply MachineComparisonCommit.machine_comparison_commit_progress.
 exists task,base,r,k. repeat split; try assumption.
 unfold register_read. rewrite <- Hcoherent.
 - eapply (Hoperands task base (machine_register_keys [r;CPSR])).
   + eapply nth_error_In; exact Hslot.
   + right; exact Hmem.
   + exact Hlookup.
   + unfold comparison_round_keys. rewrite Hcmp,Hregular; reflexivity.
   + unfold machine_register_keys. rewrite nodup_In; simpl; auto.
   + unfold AssemblyValueSemantics.loop_regular in Hregular. now apply Nat.ltb_lt in Hregular.
 - unfold AssemblyValueSemantics.loop_regular in Hregular. now apply Nat.ltb_lt in Hregular.
Qed.
