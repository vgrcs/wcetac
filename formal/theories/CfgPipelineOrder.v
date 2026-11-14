(* SPDX-License-Identifier: BSD-3-Clause
   In-order phase progression for the integrated CFG rounds. Occurrence serials
   order live tasks; program addresses may repeat or move backwards. *)
From Stdlib Require Import List Bool Arith Lia Relation_Operators.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineRoundOrdering
 AssemblyOrderSemantics ComparisonRound CfgRound CfgFreshness CfgOccurrenceOrigin
 BranchFlagDependencies MachineComparisonCommit.
Import ListNotations.
Definition cfg_order_shape core index before after :=
 round_core_task_occurrence after=round_core_task_occurrence before /\
 match round_core_task_phase before with
 | RoundMissFI=>round_core_task_phase after=RoundDI
 | RoundDI=>round_core_task_phase after=RoundDI \/
 (round_core_task_phase after=RoundEX /\ machine_round_chosen (machine_round_decode_index (round_core_slots core)) index=true)
 | RoundEX=>round_core_task_phase after=RoundMEM
 | RoundMEM=>False end.
Ltac cfg_order_result :=
 intros H Ho; inversion H; subst; simpl in Ho; inversion Ho; subst;
 unfold cfg_order_shape; simpl;
 repeat match goal with Hphase:round_core_task_phase ?task = ?phase |- context [round_core_task_phase ?task] => rewrite Hphase end; simpl; auto.
Lemma cfg_comparison_order_shape program core index before keys output after :
 comparison_round_comparison_stage program core (machine_round_decode_index (round_core_slots core)) index before keys=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after -> cfg_order_shape core index before after.
Proof.
 unfold comparison_round_comparison_stage. destruct (round_core_task_phase before) eqn:Hp; try discriminate.
 - cfg_order_result.
 - destruct (machine_round_chosen (machine_round_decode_index (round_core_slots core)) index && comparison_round_clear program core keys) eqn:Hg.
   + apply andb_true_iff in Hg as [Hchosen _]. cfg_order_result.
   + cfg_order_result.
 - cfg_order_result.
Qed.
Lemma cfg_base_order_shape program model core index before base output after :
 comparison_round_base_stage program model core (machine_round_decode_index (round_core_slots core)) index before base=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after -> cfg_order_shape core index before after.
Proof.
 unfold comparison_round_base_stage. destruct (comparison_round_keys (OrderBase base)); try discriminate.
 destruct (order_comparison base); [apply cfg_comparison_order_shape|].
 destruct (round_core_task_phase before) eqn:Hp;
 try (apply machine_round_advance_active_shape).
 destruct (machine_round_chosen (machine_round_decode_index (round_core_slots core)) index && comparison_round_clear program core l) eqn:Hg.
 - apply andb_true_iff in Hg as [Hchosen _]. cfg_order_result.
 - cfg_order_result.
Qed.
Lemma cfg_branch_order_shape program state core index before output after :
 cfg_branch_stage program state core (machine_round_decode_index (round_core_slots core)) index before=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after -> cfg_order_shape core index before after.
Proof.
 unfold cfg_branch_stage. destruct (round_core_task_phase before) eqn:Hp; try discriminate.
 - cfg_order_result.
 - destruct (machine_round_chosen (machine_round_decode_index (round_core_slots core)) index &&
 branch_machine_flags_clear program (occurrence_number (round_core_task_occurrence before)) (round_core_slots core)) eqn:Hg.
   + apply andb_true_iff in Hg as [Hchosen _].
     destruct (BranchControlEffects.branch_decode_effect program (round_core_task_occurrence before) state) as [[captured next]|]; try discriminate.
     cfg_order_result.
   + cfg_order_result.
 - cfg_order_result.
Qed.
Lemma cfg_other_order_shape program model core index before output after :
 comparison_round_other_slot program model core (machine_round_decode_index (round_core_slots core)) index (RoundActive before)=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after -> cfg_order_shape core index before after.
Proof.
 unfold comparison_round_other_slot.
 destruct (program (occurrence_address (round_core_task_occurrence before))) as [[base|condition target]|]; try discriminate.
 - destruct (comparison_round_base_stage program model core (machine_round_decode_index (round_core_slots core)) index before base) as [out|reason] eqn:Hs; try discriminate.
   destruct (machine_round_output_retirement out); try discriminate.
   intro H; inversion H; subst. eapply cfg_base_order_shape; eauto.
 - destruct (round_core_task_phase before) eqn:Hp; try discriminate.
   + cfg_order_result.
   + destruct (branch_machine_flags_clear program (occurrence_number (round_core_task_occurrence before)) (round_core_slots core)); try discriminate.
     cfg_order_result.
Qed.
Definition cfg_order_survivor core after := exists index before,
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive before) /\
 cfg_order_shape core index before after.
Lemma cfg_slot_order_survivor program model state core retiring retired index slot output after :
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some slot ->
 cfg_slot program model state core retiring retired index slot=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after -> cfg_order_survivor core after.
Proof.
 intros Hslot. unfold cfg_slot. destruct (machine_round_chosen retiring index); [intro H; inversion H; discriminate|].
 destruct slot as [reuse|before]; [intro H; inversion H; discriminate|].
 destruct (cfg_is_branch program before); intros H Ho; exists index,before; split; [exact Hslot| |exact Hslot|].
 - eapply cfg_branch_order_shape; eauto.
 - eapply cfg_other_order_shape; eauto.
Qed.
Definition cfg_order_origin core slot := match slot with
 | RoundReusable _=>True
 | RoundActive task=>cfg_order_survivor core task \/
 (machine_round_task_serial task=round_core_next_issue core /\ machine_round_phase_rank (round_core_task_phase task)<=1)%nat end.
Lemma cfg_issue_order_origin program model core issue :
 comparison_round_issue program model core=RoundCoreSuccess issue -> cfg_order_origin core (machine_round_issue_slot issue).
Proof.
 unfold comparison_round_issue.
 destruct (program (round_core_fetch_pc core)); [|intro H; inversion H; exact I].
 destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))); try discriminate.
 destruct (comparison_round_fetch_supported o); try discriminate.
 destruct (CacheLRU.cache_hit (round_core_cache core) (round_core_fetch_pc core));
 intro H; inversion H; right; split; simpl; auto; lia.
Qed.
Theorem cfg_assemble_order_origins program model state core next retiring retired selected published prepared :
 cfg_assemble program model state core next retiring retired selected=RoundCoreSuccess (published,prepared) ->
 Forall (cfg_order_origin core) (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))).
Proof.
 unfold cfg_assemble.
 remember (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>comparison_round_issue program model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end) as issued eqn:Hi.
 destruct issued as [issue|reason]; try discriminate.
 assert (Hissue:cfg_order_origin core (machine_round_issue_slot issue)).
 { destruct selected; destruct (machine_round_reuse_index (round_core_slots core));
 try (inversion Hi; exact I). eapply cfg_issue_order_origin; eauto. }
 destruct (cfg_slot program model state core retiring retired 0 (round_core_slot0 (round_core_slots core))) as [first|reason] eqn:H0; try discriminate.
 destruct (cfg_slot program model state core retiring retired 1 (round_core_slot1 (round_core_slots core))) as [second|reason] eqn:H1; try discriminate.
 destruct (cfg_slot program model state core retiring retired 2 (round_core_slot2 (round_core_slots core))) as [third|reason] eqn:H2; try discriminate.
 intro H; inversion H; subst prepared published.
 apply cfg_finish_slot_property; [exact I|]. apply cfg_publish_slot_property; [exact Hissue| | |].
 - destruct (machine_round_output_slot first) as [reuse|after] eqn:Ho; [exact I|]. left.
   eapply cfg_slot_order_survivor with (index:=0); [reflexivity|exact H0|exact Ho].
 - destruct (machine_round_output_slot second) as [reuse|after] eqn:Ho; [exact I|]. left.
   eapply cfg_slot_order_survivor with (index:=1); [reflexivity|exact H1|exact Ho].
 - destruct (machine_round_output_slot third) as [reuse|after] eqn:Ho; [exact I|]. left.
   eapply cfg_slot_order_survivor with (index:=2); [reflexivity|exact H2|exact Ho].
Qed.
Theorem cfg_prepare_order_origins program parameters state core published prepared :
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 Forall (cfg_order_origin core) (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))).
Proof.
 unfold cfg_prepare.
 destruct (match cfg_selected_control program state core with None=>true | Some index=>
 match nth_error (machine_round_slot_list (round_core_slots core)) index with
 | Some (RoundActive task)=>comparison_retirement_oldest task (round_core_slots core)
 | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[next retired]|]; try discriminate.
   apply cfg_assemble_order_origins.
 - apply cfg_assemble_order_origins.
Qed.

Lemma cfg_survivors_ordered core older younger :
  machine_round_ordered core ->
  cfg_order_survivor core older -> cfg_order_survivor core younger ->
  machine_round_tasks_ordered older younger.
Proof.
  intros Horder [i [before1 [Hi [O1 P1]]]] [j [before2 [Hj [O2 P2]]]].
  pose proof (nth_error_In _ _ Hi) as I1. pose proof (nth_error_In _ _ Hj) as I2.
  specialize (Horder _ _ I1 I2). unfold machine_round_tasks_ordered, machine_round_task_serial in *.
  rewrite O1,O2. intros Hage. specialize (Horder Hage).
  assert (Hminimum : machine_round_chosen (machine_round_decode_index (round_core_slots core)) j = true ->
    round_core_task_phase before1 = RoundDI -> False).
  { intros Hselected Hp. pose proof (machine_round_decode_selected_minimum _ _ _ _ Hj Hselected I1 Hp).
    unfold machine_round_task_serial in *; lia. }
  destruct (round_core_task_phase before1) eqn:Hp1;
    destruct (round_core_task_phase before2) eqn:Hp2;
    cbn [machine_round_phase_rank] in Horder; try lia; try contradiction;
    try (rewrite P1,P2; reflexivity);
    repeat match goal with
    | H : _ \/ _ |- _ => destruct H as [H|H]
    | H : _ /\ _ |- _ => destruct H
    end;
    repeat match goal with H : round_core_task_phase _ = _ |- _ => rewrite H end;
    cbn [machine_round_phase_rank]; try lia.
  all: exfalso; eapply Hminimum; eauto.
Qed.

Lemma cfg_survivor_age_phase core task : cfg_fresh core -> cfg_order_survivor core task ->
 (machine_round_task_serial task<round_core_next_issue core /\ 1<=machine_round_phase_rank (round_core_task_phase task))%nat.
Proof.
 intros Hfresh [index [before [Hslot [Hocc Hphase]]]]. split.
 - unfold machine_round_task_serial; rewrite Hocc. unfold cfg_fresh in Hfresh.
   rewrite Forall_forall in Hfresh. apply (Hfresh (RoundActive before)). eapply nth_error_In; exact Hslot.
 - destruct (round_core_task_phase before); try contradiction; try (rewrite Hphase; simpl; lia).
   destruct Hphase as [->|[-> _]]; simpl; lia.
Qed.
Theorem cfg_prepare_preserves_ordering program parameters state core published prepared :
 cfg_fresh core -> machine_round_ordered core ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 machine_round_ordered (machine_round_prepared_after prepared).
Proof.
 intros Hfresh Hordered Hstep older younger Ho Hy.
 pose proof (cfg_prepare_order_origins program parameters state core published prepared Hstep) as Horig.
 rewrite Forall_forall in Horig.
 destruct (Horig _ Ho) as [So|[Ao Po]]; destruct (Horig _ Hy) as [Sy|[Ay Py]].
 - eapply cfg_survivors_ordered; eauto.
 - destruct (cfg_survivor_age_phase core older Hfresh So) as [Aold Pold]. unfold machine_round_tasks_ordered; lia.
 - destruct (cfg_survivor_age_phase core younger Hfresh Sy) as [Ayoung Pyoung]. unfold machine_round_tasks_ordered; lia.
 - unfold machine_round_tasks_ordered; lia.
Qed.
Definition cfg_phase_serial_unique phase core := forall first second,
 In (RoundActive first) (machine_round_slot_list (round_core_slots core)) ->
 In (RoundActive second) (machine_round_slot_list (round_core_slots core)) ->
 round_core_task_phase first=phase -> round_core_task_phase second=phase ->
 machine_round_task_serial first=machine_round_task_serial second.
Lemma cfg_survivor_ex_origin core after : cfg_order_survivor core after -> round_core_task_phase after=RoundEX ->
 exists index before, nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive before) /\
 round_core_task_occurrence after=round_core_task_occurrence before /\
 machine_round_chosen (machine_round_decode_index (round_core_slots core)) index=true.
Proof.
 intros [index [before [Hslot [Hocc Hphase]]]] Hex. exists index,before; split; [exact Hslot|]. split; [exact Hocc|].
 destruct (round_core_task_phase before); try contradiction; try congruence.
 destruct Hphase as [Hdi|[Hphase Hchosen]]; congruence.
Qed.
Lemma cfg_survivor_mem_origin core after : cfg_order_survivor core after -> round_core_task_phase after=RoundMEM ->
 exists before, In (RoundActive before) (machine_round_slot_list (round_core_slots core)) /\
 round_core_task_occurrence after=round_core_task_occurrence before /\ round_core_task_phase before=RoundEX.
Proof.
 intros [index [before [Hslot [Hocc Hphase]]]] Hmem. exists before; split; [eapply nth_error_In; exact Hslot|].
 split; [exact Hocc|]. destruct (round_core_task_phase before); try contradiction; try congruence.
 destruct Hphase as [Hdi|[Hex Hchosen]]; congruence.
Qed.
Theorem cfg_prepare_ex_serial_unique program parameters state core published prepared :
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_phase_serial_unique RoundEX (machine_round_prepared_after prepared).
Proof.
 intros Hstep first second Hfirst Hsecond Hf Hs.
 pose proof (cfg_prepare_order_origins program parameters state core published prepared Hstep) as Horig.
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
Theorem cfg_prepare_mem_serial_unique program parameters state core published prepared :
 cfg_phase_serial_unique RoundEX core ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_phase_serial_unique RoundMEM (machine_round_prepared_after prepared).
Proof.
 intros Hunique Hstep first second Hfirst Hsecond Hf Hs.
 pose proof (cfg_prepare_order_origins program parameters state core published prepared Hstep) as Horig.
 rewrite Forall_forall in Horig.
 destruct (Horig _ Hfirst) as [Of|[Af Pf]]; [|rewrite Hf in Pf; simpl in Pf; lia].
 destruct (Horig _ Hsecond) as [Os|[As Ps]]; [|rewrite Hs in Ps; simpl in Ps; lia].
 destruct (cfg_survivor_mem_origin core first Of Hf) as [before1 [Hi [Ei Pi]]].
 destruct (cfg_survivor_mem_origin core second Os Hs) as [before2 [Hj [Ej Pj]]].
 unfold machine_round_task_serial; rewrite Ei,Ej. apply Hunique; auto.
Qed.
Theorem cfg_ordered_mem_oldest core task :
 machine_round_ordered core -> cfg_phase_serial_unique RoundMEM core ->
 In (RoundActive task) (machine_round_slot_list (round_core_slots core)) -> round_core_task_phase task=RoundMEM ->
 comparison_retirement_oldest task (round_core_slots core)=true.
Proof.
 intros Hordered Hunique Hin Hmem. unfold comparison_retirement_oldest,branch_pending_occurrences.
 apply forallb_forall. intros occurrence Hocc. apply in_flat_map in Hocc as [slot [Hslot Hocc]].
 destruct slot as [reuse|other]; simpl in Hocc; [contradiction|]. destruct Hocc as [<-|[]].
 apply Nat.leb_le. destruct (Nat.le_gt_cases (machine_round_task_serial task) (machine_round_task_serial other)); [exact H|].
 specialize (Hordered other task Hslot Hin H). rewrite Hmem in Hordered.
 assert (Hp:round_core_task_phase other=RoundMEM).
 { destruct (round_core_task_phase other); simpl in Hordered; try lia; reflexivity. }
 pose proof (Hunique task other Hin Hslot Hmem Hp). unfold machine_round_task_serial in *; lia.
Qed.
Definition cfg_pipeline_order_invariant core := cfg_fresh core /\ machine_round_ordered core /\
 cfg_phase_serial_unique RoundEX core /\ cfg_phase_serial_unique RoundMEM core.
Theorem cfg_prepare_preserves_pipeline_order program parameters state core published prepared :
 cfg_pipeline_order_invariant core ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_pipeline_order_invariant (machine_round_prepared_after prepared).
Proof.
 intros [Hfresh [Horder [Hex Hmem]]] Hstep. split; [eapply cfg_prepare_preserves_freshness; eauto|].
 split; [eapply cfg_prepare_preserves_ordering; eauto|]. split.
 - eapply cfg_prepare_ex_serial_unique; eauto.
 - eapply cfg_prepare_mem_serial_unique; eauto.
Qed.
Theorem cfg_initial_pipeline_order model file entry :
 cfg_pipeline_order_invariant (machine_round_initial model file entry).
Proof.
 split; [apply cfg_initial_freshness|]. split; [apply machine_round_initial_ordered|].
 split; intros first second Hin; simpl in Hin; intuition discriminate.
Qed.
Theorem cfg_prefix_pipeline_order program parameters before after :
 clos_refl_trans _ (cfg_successful_step program parameters) before after ->
 cfg_pipeline_order_invariant (snd before) -> cfg_pipeline_order_invariant (snd after).
Proof.
 intro Hrun; induction Hrun.
 - intros Hinv. destruct H as [prepared [Hstep Hafter]]. rewrite Hafter.
   eapply cfg_prepare_preserves_pipeline_order; eauto.
 - auto.
 - auto.
Qed.
From WcetProof Require Import CfgBranchDecision.
Theorem cfg_ordered_branch_retirement_progress program model state core index task :
 cfg_pipeline_order_invariant core -> cfg_branch_decisions program state core ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM -> cfg_is_branch program task=true ->
 order_pc state=occurrence_address (round_core_task_occurrence task) ->
 exists next retired, cfg_retirement program model state core index=Some (next,retired).
Proof.
 intros [_ [Horder [_ Hmem]]] Hdecisions Hslot Hphase Hbranch Hpc.
 eapply cfg_branch_retirement_progress; eauto.
 eapply cfg_ordered_mem_oldest; eauto. eapply nth_error_In; exact Hslot.
Qed.
