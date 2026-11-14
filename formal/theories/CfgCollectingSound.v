(* SPDX-License-Identifier: BSD-3-Clause
   Containment of the integrated CFG collecting operations. These statements
   quantify over represented states, without producer provenance or counts. *)
From Stdlib Require Import List Bool ZArith Lia.
From WcetProof Require Import RegisterIdentity Word32 CacheLRU MachineInstructions
 AssemblyValueSemantics AssemblyValues AssemblyOrderSemantics AssemblyOrderValues
 MachineRoundCore CollectingSlots CollectingCache CollectingRound ComparisonRound
 CollectingComparisonStages CollectingBranchBoundary BranchDecodeValues BranchControlEffects
 BranchFlagDependencies CfgRound CfgCollecting.
Import ListNotations.
Set Implicit Arguments.

Theorem acfg_issue_contains program model abstract concrete outputs actual :
 collecting_core_gamma abstract concrete ->
 acfg_issue program model abstract = RoundCoreSuccess outputs ->
 comparison_round_issue program model concrete = RoundCoreSuccess actual ->
 exists output, In output outputs /\ collecting_issue_gamma output actual.
Proof.
 intros Hcore. unfold acfg_issue,comparison_round_issue.
 rewrite <- (collecting_fetch_pc_same _ _ Hcore), <- (collecting_next_issue_same _ _ Hcore).
 destruct (program (collecting_fetch_pc abstract)) as [ins|].
 - destruct (occurrence_pc (Some (InstructionOccurrence
   (collecting_next_issue abstract) (collecting_fetch_pc abstract)))) as [pc|]; [|discriminate].
   destruct (comparison_round_fetch_supported ins); [|discriminate].
   intros Ha Hc; inversion Ha; inversion Hc; subst outputs actual; clear Ha Hc.
   eexists; split.
   + apply in_map. apply collecting_cache_outcomes_contains.
     exact (collecting_core_cache_contains _ _ Hcore).
   + unfold collecting_issue_gamma; cbn.
     assert (Hcache : cache_contains
       (cache_must_access Z.eq_dec (round_core_model_capacity model) (fun address : Z => address)
         (collecting_cache abstract) (collecting_fetch_pc abstract))
       (cache_concrete_access Z.eq_dec (round_core_model_capacity model) (fun address : Z => address)
         (round_core_cache concrete) (collecting_fetch_pc abstract))).
     { apply cache_must_access_contains. exact (collecting_core_cache_contains _ _ Hcore). }
     repeat split; auto.
     constructor. constructor; cbn; auto using collecting_capture_contains; constructor.
 - intros Ha Hc; inversion Ha; inversion Hc; subst outputs actual; clear Ha Hc.
   exists (collecting_idle_issue abstract); split; [now left|].
   rewrite (collecting_fetch_pc_same _ _ Hcore). now apply collecting_idle_issue_contains.
Qed.

Lemma acfg_pending_same a c : collecting_slots_gamma a c ->
 branch_pending_occurrences (collecting_slots_shape a) = branch_pending_occurrences c.
Proof.
 intro H. unfold branch_pending_occurrences. rewrite collecting_slots_shape_list.
 pose proof (collecting_slot_list_contains _ _ H) as Hlist.
 induction Hlist as [|x y xs ys Hslot Htail IH]; simpl; auto.
 destruct Hslot as [reuse|abst ct Htask]; simpl; rewrite IH; auto.
 now rewrite (collecting_task_occurrence_same _ _ Htask).
Qed.
Lemma acfg_flags_clear_same program selected a c : collecting_core_gamma a c ->
 branch_machine_flags_clear program selected (collecting_slots_shape (collecting_core_slots a)) =
 branch_machine_flags_clear program selected (round_core_slots c).
Proof.
 intro H. unfold branch_machine_flags_clear.
 now rewrite (acfg_pending_same (collecting_core_slots_contain _ _ H)).
Qed.

Theorem acfg_branch_stage_contains program a state ac cc decode index abst ct outputs actual :
 order_gamma a state -> collecting_core_gamma ac cc -> collecting_task_gamma abst ct ->
 acfg_branch_stage program a ac decode index abst = RoundCoreSuccess outputs ->
 cfg_branch_stage program state cc decode index ct = RoundCoreSuccess actual ->
 exists output, In output outputs /\ collecting_output_gamma output actual.
Proof.
 intros Hv Hcore Htask.
 unfold acfg_branch_stage,cfg_branch_stage.
 rewrite <- (collecting_task_phase_same _ _ Htask), <- (collecting_task_occurrence_same _ _ Htask).
 rewrite <- (acfg_flags_clear_same program (occurrence_number (collecting_task_occurrence abst)) Hcore).
 destruct (collecting_task_phase abst).
 - intros Ha Hc. inversion Ha; inversion Hc; subst. eexists; split; [now left|].
   constructor; simpl; [constructor; apply collecting_phase_set_contains; exact Htask|constructor].
 - destruct (machine_round_chosen decode index && branch_machine_flags_clear program
     (occurrence_number (collecting_task_occurrence abst)) (collecting_slots_shape (collecting_core_slots ac))).
   + destruct (branch_value_targets program (collecting_task_occurrence abst) a) as [targets|] eqn:Ht; try discriminate.
     destruct (forallb (fun b=>acfg_pc_supported (branch_value_pc b)) targets) eqn:Hvalid; try discriminate.
     destruct (branch_decode_effect program (collecting_task_occurrence abst) state) as [[captured next]|] eqn:He; try discriminate.
     intros Ha Hc. inversion Ha; inversion Hc; subst.
     destruct (@branch_value_targets_contains program (collecting_task_occurrence abst) a state captured next targets Hv Ht He) as [b [Hin Hb]].
     eexists; split; [apply in_map; exact Hin|].
     pose proof (branch_pc_same Hb) as Hpc.
     apply forallb_forall with (x:=b) in Hvalid; auto.
     unfold acfg_pc_supported in Hvalid. apply andb_true_iff in Hvalid as [Hlo Hhi].
     apply Z.leb_le in Hlo. apply Z.leb_le in Hhi.
     constructor; simpl; [constructor|constructor].
     constructor; simpl; auto using collecting_task_occurrence_same,collecting_task_pc_same,collecting_task_cache_contains.
     * rewrite (collecting_task_occurrence_same _ _ Htask). apply collecting_capture_contains; exact Hcore.
     * constructor; [split; [reflexivity|]|constructor]. simpl.
       unfold interval_gamma; simpl. rewrite <- Hpc. unfold word_minimum. lia.
   + intros Ha Hc. inversion Ha; inversion Hc; subst. eexists; split; [now left|].
     constructor; simpl; constructor; auto.
 - intros Ha Hc. inversion Ha; inversion Hc; subst. eexists; split; [now left|].
   constructor; simpl; [constructor; apply collecting_phase_set_contains; exact Htask|constructor].
 - discriminate.
Qed.

Lemma acfg_base_slot_contains program model a ac cc index abst ct ins outputs actual :
 collecting_core_gamma ac cc -> collecting_task_gamma abst ct ->
 program (occurrence_address (collecting_task_occurrence abst)) = Some (OrderBase ins) ->
 acfg_other_slot program model a ac index (CollectingActive abst) = RoundCoreSuccess outputs ->
 comparison_round_other_slot program model cc (machine_round_decode_index (round_core_slots cc))
 index (RoundActive ct) = RoundCoreSuccess actual ->
 exists output, In output outputs /\ collecting_output_gamma output actual.
Proof.
 intros Hcore Htask Hlookup.
 unfold acfg_other_slot,comparison_round_other_slot.
 rewrite <- (collecting_task_occurrence_same _ _ Htask), Hlookup.
 unfold comparison_round_base_stage.
 rewrite <- (collecting_decode_index_contains _ _ (collecting_core_slots_contain _ _ Hcore)).
 destruct (comparison_round_keys (OrderBase ins)) as [keys|]; try discriminate.
 destruct (order_comparison ins) as [cmp|].
 - unfold acfg_single.
   destruct (collecting_comparison_stage program ac (collecting_decode_index (collecting_core_slots ac)) index abst keys)
     as [out|reason] eqn:Ha; try discriminate.
   destruct (collecting_comparison_stage_contains program _ _ keys Hcore Htask Ha) as [outc [Hc Hg]].
   rewrite Hc. destruct (machine_round_output_retirement outc); try discriminate.
   intros Houtputs Hactual; inversion Houtputs; inversion Hactual; subst.
   exists out. split; auto. now left.
 - rewrite <- (collecting_task_phase_same _ _ Htask).
   destruct (collecting_task_phase abst) eqn:Hphase; try discriminate.
   + unfold acfg_single.
     destruct (collecting_advance_slot model ac (collecting_decode_index (collecting_core_slots ac)) index (CollectingActive abst))
       as [out|reason] eqn:Ha; try discriminate.
     destruct (collecting_advance_slot_contains _ _ _ _ _ _ _ _ Hcore (CollectingActiveContains _ _ Htask) Ha)
       as [outc [Hc Hg]].
     rewrite Hc. destruct (machine_round_output_retirement outc); try discriminate.
     intros Houtputs Hactual; inversion Houtputs; inversion Hactual; subst. exists out; split; auto. now left.
   + rewrite <- (collecting_comparison_clear_same program keys Hcore).
     destruct (machine_round_chosen (collecting_decode_index (collecting_core_slots ac)) index && collecting_comparison_clear program ac keys).
     * intros Ha Hc. inversion Ha; inversion Hc; subst. eexists; split; [now left|].
       constructor; simpl; [constructor; eapply collecting_decoded_contains; eauto|constructor].
     * intros Ha Hc. inversion Ha; inversion Hc; subst. eexists; split; [now left|].
       constructor; simpl; constructor; auto.
   + unfold acfg_single.
     destruct (collecting_advance_slot model ac (collecting_decode_index (collecting_core_slots ac)) index (CollectingActive abst))
       as [out|reason] eqn:Ha; try discriminate.
     destruct (collecting_advance_slot_contains _ _ _ _ _ _ _ _ Hcore (CollectingActiveContains _ _ Htask) Ha)
       as [outc [Hc Hg]].
     rewrite Hc. destruct (machine_round_output_retirement outc); try discriminate.
     intros Houtputs Hactual; inversion Houtputs; inversion Hactual; subst. exists out; split; auto. now left.
Qed.

Theorem acfg_slot_contains program model a state ac cc retiring ar cr index abst ct outputs actual :
 order_gamma a state -> collecting_core_gamma ac cc -> collecting_slot_gamma abst ct ->
 collecting_optional_retirement_gamma ar cr ->
 acfg_slot program model a ac retiring ar index abst = RoundCoreSuccess outputs ->
 cfg_slot program model state cc retiring cr index ct = RoundCoreSuccess actual ->
 exists output, In output outputs /\ collecting_output_gamma output actual.
Proof.
 intros Hv Hcore Hslot Hr. unfold acfg_slot,cfg_slot.
 destruct (machine_round_chosen retiring index).
 - intros Ha Hc. inversion Ha; inversion Hc; subst. eexists; split; [now left|].
   constructor; simpl; [constructor|exact Hr].
 - destruct Hslot as [reuse|abst ct Htask].
   + cbn [acfg_other_slot]. intros Ha Hc. inversion Ha; inversion Hc; subst.
     eexists; split; [now left|]. constructor; simpl; constructor.
   + unfold cfg_is_branch,branch_supported.
     rewrite <- (collecting_task_occurrence_same _ _ Htask).
     destruct (program (occurrence_address (collecting_task_occurrence abst))) as [[ins|condition target]|] eqn:Hlookup.
     * eapply acfg_base_slot_contains; eauto.
     * unfold acfg_other_slot. rewrite Hlookup.
       rewrite <- (collecting_decode_index_contains _ _ (collecting_core_slots_contain _ _ Hcore)).
       eapply acfg_branch_stage_contains; eauto.
     * unfold acfg_other_slot. rewrite Hlookup. discriminate.
Qed.

Lemma acfg_flush_contains keep a c : collecting_slots_gamma a c ->
 collecting_slots_gamma (acfg_flush keep a) (cfg_flush_slots keep c).
Proof.
 intros [H0 H1 H2]. constructor; cbn; destruct (machine_round_chosen keep _); auto; constructor.
Qed.
Theorem acfg_control_finish_contains selected retiring a state abstract concrete :
 order_gamma a state -> collecting_prepared_gamma abstract concrete ->
 collecting_prepared_gamma (acfg_control_finish selected retiring a abstract)
   (cfg_control_finish selected retiring state concrete).
Proof.
 intros Hv [Hcore [Hmiss Hevents]]. destruct selected as [selected|]; [|exact (conj Hcore (conj Hmiss Hevents))].
 unfold collecting_prepared_gamma,acfg_control_finish,cfg_control_finish; simpl.
 split; [|auto]. destruct Hcore. constructor; simpl; auto using acfg_flush_contains.
 destruct (match retiring with Some i=>(selected =? i)%nat | None=>false end); auto.
 now apply branch_pc_same.
Qed.

Theorem acfg_assemble_contains program model a state ac cc next nextc retiring ar cr selected outputs published actual :
 order_gamma a state -> collecting_core_gamma ac cc -> order_gamma next nextc ->
 collecting_optional_retirement_gamma ar cr ->
 acfg_assemble program model a ac next retiring ar selected = RoundCoreSuccess outputs ->
 cfg_assemble program model state cc nextc retiring cr selected = RoundCoreSuccess (published,actual) ->
 exists output, In output outputs /\ order_gamma (fst output) published /\ collecting_prepared_gamma (snd output) actual.
Proof.
 intros Hv Hcore Hnext Hr.
 unfold acfg_assemble,cfg_assemble.
 rewrite <- (collecting_reuse_index_contains _ _ (collecting_core_slots_contain _ _ Hcore)).
 remember (match selected,collecting_reuse_index (collecting_core_slots ac) with
 | None,Some _=>acfg_issue program model ac
 | _,_=>RoundCoreSuccess [collecting_idle_issue ac] end) as issues eqn:His.
 remember (match selected,collecting_reuse_index (collecting_core_slots ac) with
 | None,Some _=>comparison_round_issue program model cc
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
 (round_core_cache cc) (round_core_fetch_pc cc)) end) as issue eqn:Hic.
 destruct issues as [fresh|reason]; [|discriminate].
 destruct issue as [ci|reason]; [|intros _; discriminate].
 assert (Hissue:exists ai,In ai fresh /\ collecting_issue_gamma ai ci).
 { destruct selected; destruct (collecting_reuse_index (collecting_core_slots ac));
   try (inversion His; inversion Hic; subst; exists (collecting_idle_issue ac); split;
     [now left|now apply collecting_idle_issue_contains]).
   eapply acfg_issue_contains; eauto. }
 destruct Hissue as [ai [Hinissue Hissue]].
 destruct (acfg_slot program model a ac retiring ar 0 (collecting_slot0 (collecting_core_slots ac))) as [first|reason] eqn:Ha0; try discriminate.
 destruct (acfg_slot program model a ac retiring ar 1 (collecting_slot1 (collecting_core_slots ac))) as [second|reason] eqn:Ha1; try discriminate.
 destruct (acfg_slot program model a ac retiring ar 2 (collecting_slot2 (collecting_core_slots ac))) as [third|reason] eqn:Ha2; try discriminate.
 destruct (cfg_slot program model state cc retiring cr 0 (round_core_slot0 (round_core_slots cc))) as [c0|reason] eqn:Hc0; try (intros _; discriminate).
 destruct (cfg_slot program model state cc retiring cr 1 (round_core_slot1 (round_core_slots cc))) as [c1|reason] eqn:Hc1; try (intros _; discriminate).
 destruct (cfg_slot program model state cc retiring cr 2 (round_core_slot2 (round_core_slots cc))) as [c2|reason] eqn:Hc2; try (intros _; discriminate).
 intros Ha Hc. inversion Ha; inversion Hc; subst outputs published actual.
 destruct (collecting_core_slots_contain _ _ Hcore) as [Hs0 Hs1 Hs2].
 pose proof (@acfg_slot_contains program model a state ac cc retiring ar cr 0 _ _ first c0 Hv Hcore Hs0 Hr Ha0 Hc0) as Hout0.
 destruct Hout0 as [a0 [Hin0 Hg0]].
 pose proof (@acfg_slot_contains program model a state ac cc retiring ar cr 1 _ _ second c1 Hv Hcore Hs1 Hr Ha1 Hc1) as Hout1.
 destruct Hout1 as [a1 [Hin1 Hg1]].
 pose proof (@acfg_slot_contains program model a state ac cc retiring ar cr 2 _ _ third c2 Hv Hcore Hs2 Hr Ha2 Hc2) as Hout2.
 destruct Hout2 as [a2 [Hin2 Hg2]].
 eexists; split.
 - apply in_flat_map. exists ai; split; auto.
   apply in_flat_map. exists a0; split; auto.
   apply in_flat_map. exists a1; split; auto.
   apply in_map; exact Hin2.
 - split; [exact Hnext|]. apply acfg_control_finish_contains; auto.
   eapply collecting_publish_preparation_contains; eauto.
Qed.

Lemma acfg_selected_control_same program a state ac cc :
 order_gamma a state -> collecting_core_gamma ac cc ->
 cfg_selected_control program (acfg_location a) (acfg_shape ac) = cfg_selected_control program state cc.
Proof.
 intros Hv Hcore. unfold cfg_selected_control,acfg_location,acfg_shape.
 cbn [round_core_slots order_pc loop_pc order_core].
 rewrite (branch_pc_same Hv),collecting_slots_shape_list.
 apply collecting_find_slot_contains; [apply collecting_slot_list_contains; exact (collecting_core_slots_contain _ _ Hcore)|].
 intros x y Hg. destruct Hg as [reuse|abst ct Htask]; [reflexivity|].
 unfold cfg_is_branch; cbn [collecting_slot_shape round_core_task_occurrence].
 now rewrite (collecting_task_occurrence_same _ _ Htask).
Qed.
Lemma acfg_retiring_same ac cc : collecting_core_gamma ac cc ->
 machine_round_find_slot cfg_mem (machine_round_slot_list (collecting_slots_shape (collecting_core_slots ac))) 0 =
 machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots cc)) 0.
Proof.
 intro Hcore. rewrite collecting_slots_shape_list.
 apply collecting_find_slot_contains; [apply collecting_slot_list_contains; exact (collecting_core_slots_contain _ _ Hcore)|].
 intros x y Hg. destruct Hg as [reuse|abst ct Htask]; [reflexivity|].
 unfold cfg_mem; cbn [collecting_slot_shape round_core_task_phase].
 now rewrite (collecting_task_phase_same _ _ Htask).
Qed.

(* Complete simultaneous rounds with no retiring task, including live stages
   and selected control. This is not a drained-boundary restriction. Retirement
   rounds additionally need the architectural/core publication argument. *)
Theorem acfg_prepare_nonretiring_contains program parameters a state ac cc outputs published actual :
 order_gamma a state -> collecting_core_gamma ac cc ->
 machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots cc)) 0 = None ->
 acfg_prepare program parameters a ac = RoundCoreSuccess outputs ->
 cfg_prepare program parameters state cc = RoundCoreSuccess (published,actual) ->
 exists output, In output outputs /\ order_gamma (fst output) published /\ collecting_prepared_gamma (snd output) actual.
Proof.
 intros Hv Hcore Hnone. unfold acfg_prepare,cfg_prepare.
 rewrite (acfg_selected_control_same program Hv Hcore).
 cbn [acfg_shape round_core_slots]. rewrite (acfg_retiring_same Hcore),Hnone.
 destruct (match cfg_selected_control program state cc with
 | None=>true
 | Some index=>match nth_error (machine_round_slot_list (collecting_slots_shape (collecting_core_slots ac))) index with
   | Some (RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (collecting_slots_shape (collecting_core_slots ac))
   | _=>false end end); try discriminate.
 destruct (match cfg_selected_control program state cc with
 | None=>true
 | Some index=>match nth_error (machine_round_slot_list (round_core_slots cc)) index with
   | Some (RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots cc)
   | _=>false end end); try (intros _; discriminate).
 eapply acfg_assemble_contains; eauto. constructor.
Qed.

(* Committing the architectural result must also cover private keys. The base
   file is the buffered numeric commit, or the unchanged file for CMP/branch. *)
Theorem acfg_commit_registers_contains base actual next state :
 order_gamma next state -> machine_registers_gamma base actual ->
 (forall key, (key < 15)%nat -> actual key = loop_registers (order_core state) key) ->
 machine_registers_gamma (acfg_commit_registers base next)
   (register_write actual R15 (word_wrap (order_pc state))).
Proof.
 intros Hv Hbase Hagree key. unfold acfg_commit_registers,register_write.
 replace (register_key R15) with 15%nat by reflexivity. destruct (Nat.eqb key 15) eqn:Hpc.
 - rewrite (branch_pc_same Hv). apply machine_singleton_contains.
 - destruct (key <? 15)%nat eqn:Hgp; [|apply Hbase].
   apply Nat.ltb_lt in Hgp. rewrite (Hagree key Hgp).
   exact (proj2 (proj2 (proj1 Hv)) key Hgp).
Qed.

Definition cfg_retirement_base program state core task :=
 match program (order_pc state) with
 | Some (OrderBase ins)=>match order_comparison ins with
   | None=>machine_commit (round_core_registers core) (round_core_task_results task)
   | Some _=>round_core_registers core end
 | _=>round_core_registers core end.

Lemma cfg_retirement_fields program model state core index task next retired :
 (forall key, (key < 15)%nat -> round_core_registers core key = loop_registers (order_core state) key) ->
 nth_error (machine_round_slot_list (round_core_slots core)) index = Some (RoundActive task) ->
 cfg_retirement program model state core index = Some (next,retired) ->
 machine_round_retired_registers retired = register_write (cfg_retirement_base program state core task) R15 (word_wrap (order_pc next)) /\
 machine_round_retired_event retired = RoundRetireObservation (round_core_task_occurrence task) (order_pc next) (round_core_task_cache task) /\
 (forall key, (key < 15)%nat -> cfg_retirement_base program state core task key = loop_registers (order_core next) key).
Proof.
 intros Hcoherent Hslot. unfold cfg_retirement. rewrite Hslot.
 destruct (machine_round_phase_eqb (round_core_task_phase task) RoundMEM &&
   MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core) &&
   Z.eqb (order_pc state) (occurrence_address (round_core_task_occurrence task))) eqn:Hguard; try discriminate.
 apply andb_true_iff in Hguard as [Hguard Hpc]. apply andb_true_iff in Hguard as [Hphase Hold].
 assert (Ephase:round_core_task_phase task=RoundMEM).
 { destruct (round_core_task_phase task); discriminate || reflexivity. }
 unfold cfg_retirement_base.
 destruct (program (order_pc state)) as [[ins|condition target]|] eqn:Hlookup; try discriminate.
 - destruct (order_comparison ins) as [comparison|] eqn:Hcomparison.
   + destruct (MachineComparisonCommit.machine_comparison_commit program state core index) as [[[published after] event]|] eqn:Hcommit; try discriminate.
     intro H; inversion H; subst next retired.
     pose proof (MachineComparisonCommit.machine_comparison_commit_sound program state core index Hcommit) as [_ [Hregs [Hafter _]]].
     split; [exact Hafter|]. split.
     * unfold MachineComparisonCommit.machine_comparison_commit in Hcommit. rewrite Hslot,Hold in Hcommit.
       destruct (MachineComparisonCommit.comparison_replace_slot (round_core_slots core) index); try discriminate.
       destruct (MachineComparisonCommit.comparison_task_commit program task state); inversion Hcommit; reflexivity.
     * intros key Hkey. rewrite Hregs; auto.
   + destruct (order_next program state) as [published|] eqn:Hnext; try discriminate.
     unfold machine_round_advance_slot. destruct (machine_round_instruction model (round_core_task_occurrence task)); try discriminate.
     rewrite Ephase. cbn [machine_round_output_retirement machine_round_retired_registers machine_round_retired_event
       MachineRetirement.retirement_finish_concrete MachineRetirement.retirement_registers MachineRetirement.retirement_next_pc cfg_retired_pc_agrees].
     destruct (cfg_registers_agree (loop_registers (order_core published))
       (register_write (machine_commit (round_core_registers core) (round_core_task_results task)) R15 (word_wrap (round_core_task_sequential_pc task))) &&
       Z.eqb (round_core_task_sequential_pc task) (order_pc published)) eqn:Hchecked; try discriminate.
     apply andb_true_iff in Hchecked as [Hregs Htarget]. apply Z.eqb_eq in Htarget.
     intro H; inversion H; subst next retired. rewrite Htarget. split; [reflexivity|]. split; [reflexivity|].
     intros key Hkey. pose proof (@cfg_registers_agree_sound _ _ Hregs key Hkey) as Hreg.
     unfold register_write in Hreg. replace (register_key R15) with 15%nat in Hreg by reflexivity.
     assert (E:(key =? 15)%nat=false) by (apply Nat.eqb_neq; lia).
     rewrite E in Hreg. symmetry; exact Hreg.
 - destruct (order_next program state) as [published|] eqn:Hnext; try discriminate.
   destruct (round_core_task_results task) as [|[reg target'] rest]; try discriminate.
   destruct reg; try discriminate. destruct rest; try discriminate.
   destruct (Z.eqb target' (order_pc published)) eqn:Htarget; try discriminate.
   apply Z.eqb_eq in Htarget. intro H; inversion H; subst next retired. rewrite Htarget.
   split; [reflexivity|]. split; [reflexivity|].
   unfold order_next in Hnext. rewrite Hlookup in Hnext.
   inversion Hnext; subst published. simpl. exact Hcoherent.
Qed.

Lemma acfg_nth_contains xs ys index x : Forall2 collecting_slot_gamma xs ys ->
 nth_error xs index = Some x ->
 exists y, nth_error ys index = Some y /\ collecting_slot_gamma x y.
Proof.
 intros H. revert index. induction H as [|a c xs ys Hg Htail IH]; intros [|index] Hnth; simpl in *; try discriminate.
 - inversion Hnth; subst. eauto.
 - eapply IH; eauto.
Qed.
Theorem acfg_retirements_contains program model a state ac cc index outputs next retired :
 order_gamma a state -> collecting_core_gamma ac cc ->
 (forall key, (key < 15)%nat -> round_core_registers cc key = loop_registers (order_core state) key) ->
 acfg_retirements program a ac index = RoundCoreSuccess outputs ->
 cfg_retirement program model state cc index = Some (next,retired) ->
 exists output, In output outputs /\ order_gamma (fst output) next /\ collecting_retirement_gamma (snd output) retired.
Proof.
 intros Hv Hcore Hcoherent Ha Hc.
 pose proof (@cfg_retirement_architectural program model state cc index next retired Hc) as Hstep.
 unfold acfg_retirements in Ha.
 destruct (nth_error (collecting_slot_list (collecting_core_slots ac)) index) as [[reuse|task]|] eqn:Hslot; try discriminate.
 cbn [collecting_slot_shape] in Ha.
 destruct (machine_round_phase_eqb (collecting_task_phase task) RoundMEM &&
 MachineComparisonCommit.comparison_retirement_oldest
 (MachineRoundTask (collecting_task_occurrence task) (collecting_task_sequential_pc task) (collecting_task_phase task) (fun _=>0%Z) [] (fun _=>None))
 (collecting_slots_shape (collecting_core_slots ac)) &&
 Z.eqb (branch_value_pc a) (occurrence_address (collecting_task_occurrence task))); try discriminate.
 destruct (order_successors program a) as [nexts|] eqn:Hnexts; try discriminate.
 inversion Ha; subst outputs.
 destruct (order_successors_sound program a state next nexts Hv Hnexts Hstep) as [b [Hin Hb]].
 destruct (@acfg_nth_contains _ _ index _ (collecting_slot_list_contains _ _ (collecting_core_slots_contain _ _ Hcore)) Hslot)
 as [slotc [Hslotc Hslotgamma]]. inversion Hslotgamma as [|abst ct Htask]; subst.
 pose proof (@cfg_retirement_fields program model state cc index ct next retired Hcoherent Hslotc Hc)
 as [Hregs [Hevent Hagree]].
 eexists; split; [apply in_map; exact Hin|]. split; [exact Hb|].
 constructor; simpl.
 - rewrite Hregs. apply acfg_commit_registers_contains; auto.
   unfold acfg_retirement_base,cfg_retirement_base. rewrite (branch_pc_same Hv).
   destruct (program (order_pc state)) as [[ins|condition target]|];
   try (exact (collecting_registers_contain _ _ Hcore)).
   destruct (order_comparison ins); [exact (collecting_registers_contain _ _ Hcore)|].
   apply machine_commit_contains; [exact (collecting_registers_contain _ _ Hcore)|].
   exact (collecting_task_results_contain _ _ Htask).
 - rewrite Hevent,(branch_pc_same Hb),(collecting_task_occurrence_same _ _ Htask).
   constructor. exact (collecting_task_cache_contains _ _ Htask).
Qed.

Lemma acfg_concat_member A B (f:A -> machine_round_result (list B)) xs outputs x :
 acfg_concat f xs = RoundCoreSuccess outputs -> In x xs ->
 exists ys, f x = RoundCoreSuccess ys /\ forall y, In y ys -> In y outputs.
Proof.
 revert outputs. induction xs as [|head tail IH]; intros outputs H Hin; [contradiction|].
 simpl in H. destruct (f head) as [ys|reason] eqn:Hhead; try discriminate.
 destruct (acfg_concat f tail) as [zs|reason] eqn:Htail; try discriminate.
 inversion H; subst outputs. destruct Hin as [E|Hin].
 - subst head. exists ys; split; auto. intros y Hy; apply in_or_app; auto.
 - destruct (IH _ eq_refl Hin) as [ws [Hw Hcover]]. exists ws; split; auto.
   intros y Hy; apply in_or_app; right; auto.
Qed.

(* Full successful-round containment. No schedule supplied by the producer,
   traversal bound or drained-entry condition appears in this statement. *)
Theorem acfg_prepare_contains program parameters a state ac cc outputs published actual :
 order_gamma a state -> collecting_core_gamma ac cc ->
 (forall key, (key < 15)%nat -> round_core_registers cc key = loop_registers (order_core state) key) ->
 acfg_prepare program parameters a ac = RoundCoreSuccess outputs ->
 cfg_prepare program parameters state cc = RoundCoreSuccess (published,actual) ->
 exists output, In output outputs /\ order_gamma (fst output) published /\ collecting_prepared_gamma (snd output) actual.
Proof.
 intros Hv Hcore Hcoherent. unfold acfg_prepare,cfg_prepare.
 rewrite (acfg_selected_control_same program Hv Hcore).
 cbn [acfg_shape round_core_slots]. rewrite (acfg_retiring_same Hcore).
 destruct (match cfg_selected_control program state cc with
 | None=>true
 | Some index=>match nth_error (machine_round_slot_list (collecting_slots_shape (collecting_core_slots ac))) index with
   | Some (RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (collecting_slots_shape (collecting_core_slots ac))
   | _=>false end end); try discriminate.
 destruct (match cfg_selected_control program state cc with
 | None=>true
 | Some index=>match nth_error (machine_round_slot_list (round_core_slots cc)) index with
   | Some (RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots cc)
   | _=>false end end); try (intros _; discriminate).
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots cc)) 0) as [index|].
 - destruct (acfg_retirements program a ac index) as [nexts|reason] eqn:Ha; try discriminate.
   destruct (cfg_retirement program (comparison_round_model program parameters) state cc index) as [[next retired]|] eqn:Hc; try (intros _; discriminate).
   intros Hconcat Hassemble.
   destruct (@acfg_retirements_contains program (comparison_round_model program parameters) a state ac cc index nexts next retired
     Hv Hcore Hcoherent Ha Hc) as [[b ar] [Hin [Hb Hr]]].
   destruct (@acfg_concat_member _ _ _ _ _ _ Hconcat Hin) as [ys [Hys Hcover]].
   destruct (@acfg_assemble_contains program (comparison_round_model program parameters) a state ac cc b next
     (Some index) (Some ar) (Some retired) (cfg_selected_control program state cc) ys published actual
     Hv Hcore Hb (CollectingSomeRetirementContains _ _ Hr) Hys Hassemble) as [output [Hout Hg]].
   exists output; split; auto.
 - eapply acfg_assemble_contains; eauto. constructor.
Qed.

Lemma cfg_assemble_registers program model state core next retiring retired selected published prepared :
 cfg_assemble program model state core next retiring retired selected = RoundCoreSuccess (published,prepared) ->
 round_core_registers (machine_round_prepared_after prepared) =
 match retired with Some r=>machine_round_retired_registers r | None=>round_core_registers core end.
Proof.
 unfold cfg_assemble.
 destruct (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>comparison_round_issue program model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end); try discriminate.
 destruct (cfg_slot program model state core retiring retired 0 (round_core_slot0 (round_core_slots core))); try discriminate;
 destruct (cfg_slot program model state core retiring retired 1 (round_core_slot1 (round_core_slots core))); try discriminate;
 destruct (cfg_slot program model state core retiring retired 2 (round_core_slot2 (round_core_slots core))); try discriminate.
 intro H; inversion H; subst. destruct selected; reflexivity.
Qed.
Lemma cfg_retirement_gp_coherent program model state core index next retired :
 (forall key, (key < 15)%nat -> round_core_registers core key = loop_registers (order_core state) key) ->
 cfg_retirement program model state core index = Some (next,retired) ->
 forall key, (key < 15)%nat -> machine_round_retired_registers retired key = loop_registers (order_core next) key.
Proof.
 intros Hcoherent Hretire.
 destruct (nth_error (machine_round_slot_list (round_core_slots core)) index) as [[reuse|task]|] eqn:Hslot;
 try (unfold cfg_retirement in Hretire; rewrite Hslot in Hretire; discriminate).
 destruct (@cfg_retirement_fields program model state core index task next retired Hcoherent Hslot Hretire)
 as [Hregs [_ Hagree]]. intros key Hkey. rewrite Hregs. unfold register_write.
 replace (register_key R15) with 15%nat by reflexivity.
 assert (E:(key =? 15)%nat=false) by (apply Nat.eqb_neq; lia).
 rewrite E. auto.
Qed.
Theorem cfg_prepare_preserves_gp_coherence program parameters state core published prepared :
 (forall key, (key < 15)%nat -> round_core_registers core key = loop_registers (order_core state) key) ->
 cfg_prepare program parameters state core = RoundCoreSuccess (published,prepared) ->
 forall key, (key < 15)%nat ->
 round_core_registers (machine_round_prepared_after prepared) key = loop_registers (order_core published) key.
Proof.
 intros Hcoherent. unfold cfg_prepare.
 destruct (match cfg_selected_control program state core with
 | None=>true
 | Some index=>match nth_error (machine_round_slot_list (round_core_slots core)) index with
   | Some (RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)
   | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[next retired]|] eqn:Hretire; try discriminate.
   intro H. pose proof (@cfg_assemble_architecture program _ state core next (Some index) (Some retired) _ published prepared H) as E; subst published.
   rewrite (@cfg_assemble_registers program _ state core next (Some index) (Some retired) _ next prepared H).
   eapply cfg_retirement_gp_coherent; eauto.
 - intro H. pose proof (@cfg_assemble_architecture program _ state core state None None _ published prepared H) as E; subst published.
   rewrite (@cfg_assemble_registers program _ state core state None None _ state prepared H). exact Hcoherent.
Qed.

Theorem cfg_initial_gp_coherence model file entry zero signed unsigned :
 forall key, (key < 15)%nat ->
 round_core_registers (machine_round_initial model file entry) key =
 loop_registers (order_core (OrderState (LoopState entry file zero) signed unsigned)) key.
Proof. reflexivity. Qed.
