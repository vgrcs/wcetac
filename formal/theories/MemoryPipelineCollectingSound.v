(* SPDX-License-Identifier: BSD-3-Clause
   Containment of the integrated CFG collecting operations. These statements
   quantify over represented states, without producer provenance or counts. *)
From Stdlib Require Import List Bool ZArith Lia.
From WcetProof Require Import RegisterIdentity Word32 CacheLRU MachineInstructions
 AssemblyValueSemantics AssemblyValues AssemblyOrderSemantics AssemblyOrderValues
 MachineRoundCore CollectingSlots CollectingCache CollectingRound ComparisonRound
 CollectingComparisonStages CollectingBranchBoundary BranchDecodeValues BranchControlEffects
 BranchFlagDependencies CfgRound CfgCollecting CfgCollectingSound AssemblyMemoryCFG AssemblyWordMemory
 MemoryPipelineEffects MemoryPipelineRound MemoryPipelineCollecting MachineComparisonCommit.
Import ListNotations.
Set Implicit Arguments.

Theorem amemory_issue_contains p model abstract concrete outputs actual :
 collecting_core_gamma abstract concrete ->
 amemory_issue p model abstract = RoundCoreSuccess outputs ->
 memory_pipeline_issue p model concrete = RoundCoreSuccess actual ->
 exists output, In output outputs /\ collecting_issue_gamma output actual.
Proof.
 intros Hcore. unfold amemory_issue,memory_pipeline_issue.
 rewrite <- (collecting_fetch_pc_same _ _ Hcore), <- (collecting_next_issue_same _ _ Hcore).
 destruct (memory_cfg_image p (collecting_fetch_pc abstract)) as [ins|].
 - destruct (occurrence_pc (Some (InstructionOccurrence
   (collecting_next_issue abstract) (collecting_fetch_pc abstract)))) as [pc|]; [|discriminate].
   destruct (memory_pipeline_supported ins); [|discriminate].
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

Lemma amemory_flags_clear_same p selected a c : collecting_core_gamma a c ->
 memory_pipeline_flags_clear p selected (acfg_shape a)=memory_pipeline_flags_clear p selected c.
Proof.
 intro H; unfold memory_pipeline_flags_clear,acfg_shape; cbn [round_core_slots].
 rewrite collecting_slots_shape_list.
 pose proof(collecting_slot_list_contains _ _ (collecting_core_slots_contain _ _ H)) as Hlist.
 induction Hlist as [|x y xs ys Hslot Htail IH]; [reflexivity|].
 cbn [map forallb]. rewrite IH.
 destruct Hslot as [reuse|abst ct Htask]; cbn; auto.
 now rewrite(collecting_task_occurrence_same _ _ Htask).
Qed.
Lemma amemory_reservations_same p a c : collecting_slot_gamma a c ->
 memory_pipeline_reservations p (collecting_slot_shape a)=memory_pipeline_reservations p c.
Proof.
 intro H; destruct H as [reuse|abst ct Htask]; [reflexivity|].
 unfold memory_pipeline_reservations; cbn [collecting_slot_shape round_core_task_phase round_core_task_occurrence].
 now rewrite(collecting_task_phase_same _ _ Htask),(collecting_task_occurrence_same _ _ Htask).
Qed.
Lemma amemory_clear_same p keys a c : collecting_core_gamma a c ->
 memory_pipeline_clear p (acfg_shape a) keys=memory_pipeline_clear p c keys.
Proof.
 intro H; unfold memory_pipeline_clear,acfg_shape; cbn [round_core_slots].
 rewrite collecting_slots_shape_list.
 pose proof(collecting_slot_list_contains _ _ (collecting_core_slots_contain _ _ H)) as Hlist.
 induction Hlist as [|x y xs ys Hslot Htail IH]; [reflexivity|].
 cbn [map forallb]. now rewrite(amemory_reservations_same p Hslot),IH.
Qed.
Theorem amemory_branch_contains p a state ac cc decode index abst ct outputs actual :
 order_gamma a state -> collecting_core_gamma ac cc -> collecting_task_gamma abst ct ->
 amemory_branch p a ac decode index abst = RoundCoreSuccess outputs ->
 memory_pipeline_branch p state cc decode index ct = RoundCoreSuccess actual ->
 exists output, In output outputs /\ collecting_output_gamma output actual.
Proof.
 intros Hv Hcore Htask.
 unfold amemory_branch,memory_pipeline_branch.
 rewrite <- (collecting_task_phase_same _ _ Htask), <- (collecting_task_occurrence_same _ _ Htask).
 rewrite <- (amemory_flags_clear_same p (occurrence_number (collecting_task_occurrence abst)) Hcore).
 destruct (collecting_task_phase abst).
 - intros Ha Hc. inversion Ha; inversion Hc; subst. eexists; split; [now left|].
   constructor; simpl; [constructor; apply collecting_phase_set_contains; exact Htask|constructor].
 - destruct (machine_round_chosen decode index && memory_pipeline_flags_clear p
     (occurrence_number (collecting_task_occurrence abst)) (acfg_shape ac)).
   + destruct (branch_value_targets (memory_pipeline_order_image p) (collecting_task_occurrence abst) a) as [targets|] eqn:Ht; try discriminate.
     destruct (forallb (fun b=>acfg_pc_supported (branch_value_pc b)) targets) eqn:Hvalid; try discriminate.
     destruct (branch_decode_effect (memory_pipeline_order_image p) (collecting_task_occurrence abst) state) as [[captured next]|] eqn:He; try discriminate.
     intros Ha Hc. inversion Ha; inversion Hc; subst.
     destruct (@branch_value_targets_contains (memory_pipeline_order_image p) (collecting_task_occurrence abst) a state captured next targets Hv Ht He) as [b [Hin Hb]].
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


Theorem amemory_other_slot_contains p model a state ac cc index abst ct outputs actual :
 order_gamma a state -> collecting_core_gamma ac cc -> collecting_slot_gamma abst ct ->
 amemory_other_slot p model a ac index abst=RoundCoreSuccess outputs ->
 memory_pipeline_other_slot p model state cc index ct=RoundCoreSuccess actual ->
 exists output,In output outputs /\ collecting_output_gamma output actual.
Proof.
 intros Hv Hcore Hslot. destruct Hslot as [reuse|abst ct Htask].
 - cbn [amemory_other_slot memory_pipeline_other_slot].
   intros Ha Hc; inversion Ha; inversion Hc; subst. eexists; split; [now left|].
   constructor; simpl; constructor.
 - unfold amemory_other_slot,memory_pipeline_other_slot.
   rewrite <- (collecting_task_occurrence_same _ _ Htask).
   rewrite <- (collecting_decode_index_contains _ _ (collecting_core_slots_contain _ _ Hcore)).
   destruct(memory_cfg_image p (occurrence_address(collecting_task_occurrence abst))) as [[ins|ins]|] eqn:Hi; try discriminate.
   + destruct ins as [ins|condition target].
     * cbn [memory_pipeline_keys]. destruct(comparison_round_keys (OrderBase ins)) as [keys|] eqn:Hkeys; try discriminate.
       rewrite <- (collecting_task_phase_same _ _ Htask).
       destruct(collecting_task_phase abst) eqn:Hphase; try discriminate.
       -- unfold comparison_round_base_stage; rewrite Hkeys.
          destruct(order_comparison ins) eqn:Hcmp.
          ++ unfold acfg_single. destruct(collecting_comparison_stage (memory_pipeline_order_image p) ac None index abst keys) as [out|reason] eqn:Ha; try discriminate.
             destruct(collecting_comparison_stage_contains (memory_pipeline_order_image p) None index keys Hcore Htask Ha) as [outc [Hc Hg]].
             rewrite Hc. intros H1 H2; inversion H1; inversion H2; subst. exists out; split; auto. now left.
          ++ rewrite <- (collecting_task_phase_same _ _ Htask),Hphase.
             unfold acfg_single. destruct(collecting_advance_slot model ac None index (CollectingActive abst)) as [out|reason] eqn:Ha; try discriminate.
             destruct(collecting_advance_slot_contains _ _ _ _ _ _ _ _ Hcore (CollectingActiveContains _ _ Htask) Ha) as [outc [Hc Hg]].
             rewrite Hc. intros H1 H2; inversion H1; inversion H2; subst. exists out; split; auto. now left.
       -- rewrite <- (amemory_clear_same p keys Hcore).
          destruct(machine_round_chosen (collecting_decode_index(collecting_core_slots ac)) index && memory_pipeline_clear p (acfg_shape ac) keys).
          ++ intros Ha Hc; inversion Ha; inversion Hc; subst. eexists; split; [now left|].
             constructor; simpl; [constructor; eapply collecting_decoded_contains; eauto|constructor].
          ++ intros Ha Hc; inversion Ha; inversion Hc; subst. eexists; split; [now left|].
             constructor; simpl; constructor; auto.
       -- unfold comparison_round_base_stage; rewrite Hkeys.
          destruct(order_comparison ins) eqn:Hcmp.
          ++ unfold acfg_single. destruct(collecting_comparison_stage (memory_pipeline_order_image p) ac None index abst keys) as [out|reason] eqn:Ha; try discriminate.
             destruct(collecting_comparison_stage_contains (memory_pipeline_order_image p) None index keys Hcore Htask Ha) as [outc [Hc Hg]].
             rewrite Hc. intros H1 H2; inversion H1; inversion H2; subst. exists out; split; auto. now left.
          ++ rewrite <- (collecting_task_phase_same _ _ Htask),Hphase.
             unfold acfg_single. destruct(collecting_advance_slot model ac None index (CollectingActive abst)) as [out|reason] eqn:Ha; try discriminate.
             destruct(collecting_advance_slot_contains _ _ _ _ _ _ _ _ Hcore (CollectingActiveContains _ _ Htask) Ha) as [outc [Hc Hg]].
             rewrite Hc. intros H1 H2; inversion H1; inversion H2; subst. exists out; split; auto. now left.
     * eapply amemory_branch_contains; eauto.
   + destruct(memory_pipeline_keys (MemoryCfgAccess ins)) as [keys|]; try discriminate.
     rewrite <- (collecting_task_phase_same _ _ Htask).
     destruct(collecting_task_phase abst) eqn:Hphase; try discriminate.
     * intros Ha Hc; inversion Ha; inversion Hc; subst. eexists; split; [now left|].
       constructor; simpl; [constructor; apply collecting_phase_set_contains; exact Htask|constructor].
     * rewrite <- (amemory_clear_same p keys Hcore).
       destruct(machine_round_chosen (collecting_decode_index(collecting_core_slots ac)) index && memory_pipeline_clear p (acfg_shape ac) keys).
       -- intros Ha Hc; inversion Ha; inversion Hc; subst. eexists; split; [now left|].
          constructor; simpl; [constructor; eapply collecting_decoded_contains; eauto|constructor].
       -- intros Ha Hc; inversion Ha; inversion Hc; subst. eexists; split; [now left|].
          constructor; simpl; constructor; auto.
     * intros Ha Hc; inversion Ha; inversion Hc; subst. eexists; split; [now left|].
       constructor; simpl; [constructor; apply collecting_executed_contains; [exact Htask|constructor]|constructor].
Qed.
Theorem amemory_slot_contains p model a state ac cc retiring ar cr index abst ct outputs actual :
 order_gamma a state -> collecting_core_gamma ac cc -> collecting_slot_gamma abst ct ->
 collecting_optional_retirement_gamma ar cr ->
 amemory_slot p model a ac retiring ar index abst=RoundCoreSuccess outputs ->
 memory_pipeline_slot p model state cc retiring cr index ct=RoundCoreSuccess actual ->
 exists output,In output outputs /\ collecting_output_gamma output actual.
Proof.
 intros Hv Hcore Hslot Hr; unfold amemory_slot,memory_pipeline_slot.
 destruct(machine_round_chosen retiring index).
 - intros Ha Hc; inversion Ha; inversion Hc; subst. eexists; split; [now left|].
   constructor; simpl; [constructor|exact Hr].
 - eapply amemory_other_slot_contains; eauto.
Qed.

Theorem amemory_assemble_contains p model a state ac cc next nextc retiring ar cr selected outputs published actual :
 memory_cfg_gamma a state -> collecting_core_gamma ac cc -> memory_cfg_gamma next nextc ->
 collecting_optional_retirement_gamma ar cr ->
 amemory_assemble p model a ac next retiring ar selected = RoundCoreSuccess outputs ->
 memory_pipeline_assemble p model state cc nextc retiring cr selected = RoundCoreSuccess (published,actual) ->
 exists output, In output outputs /\ memory_cfg_gamma (fst output) published /\ collecting_prepared_gamma (snd output) actual.
Proof.
 intros Hv Hcore Hnext Hr.
 unfold amemory_assemble,memory_pipeline_assemble.
 rewrite <- (collecting_reuse_index_contains _ _ (collecting_core_slots_contain _ _ Hcore)).
 remember (match selected,collecting_reuse_index (collecting_core_slots ac) with
 | None,Some _=>amemory_issue p model ac
 | _,_=>RoundCoreSuccess [collecting_idle_issue ac] end) as issues eqn:His.
 remember (match selected,collecting_reuse_index (collecting_core_slots ac) with
 | None,Some _=>memory_pipeline_issue p model cc
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
 (round_core_cache cc) (round_core_fetch_pc cc)) end) as issue eqn:Hic.
 destruct issues as [fresh|reason]; [|discriminate].
 destruct issue as [ci|reason]; [|intros _; discriminate].
 assert (Hissue:exists ai,In ai fresh /\ collecting_issue_gamma ai ci).
 { destruct selected; destruct (collecting_reuse_index (collecting_core_slots ac));
   try (inversion His; inversion Hic; subst; exists (collecting_idle_issue ac); split;
     [now left|now apply collecting_idle_issue_contains]).
   eapply amemory_issue_contains; eauto. }
 destruct Hissue as [ai [Hinissue Hissue]].
 destruct (amemory_slot p model (fst a) ac retiring ar 0 (collecting_slot0 (collecting_core_slots ac))) as [first|reason] eqn:Ha0; try discriminate.
 destruct (amemory_slot p model (fst a) ac retiring ar 1 (collecting_slot1 (collecting_core_slots ac))) as [second|reason] eqn:Ha1; try discriminate.
 destruct (amemory_slot p model (fst a) ac retiring ar 2 (collecting_slot2 (collecting_core_slots ac))) as [third|reason] eqn:Ha2; try discriminate.
 destruct (memory_pipeline_slot p model (fst state) cc retiring cr 0 (round_core_slot0 (round_core_slots cc))) as [c0|reason] eqn:Hc0; try (intros _; discriminate).
 destruct (memory_pipeline_slot p model (fst state) cc retiring cr 1 (round_core_slot1 (round_core_slots cc))) as [c1|reason] eqn:Hc1; try (intros _; discriminate).
 destruct (memory_pipeline_slot p model (fst state) cc retiring cr 2 (round_core_slot2 (round_core_slots cc))) as [c2|reason] eqn:Hc2; try (intros _; discriminate).
 intros Ha Hc. inversion Ha; inversion Hc; subst outputs published actual.
 destruct (collecting_core_slots_contain _ _ Hcore) as [Hs0 Hs1 Hs2].
 pose proof (@amemory_slot_contains p model (fst a) (fst state) ac cc retiring ar cr 0 _ _ first c0 (proj1 Hv) Hcore Hs0 Hr Ha0 Hc0) as Hout0.
 destruct Hout0 as [a0 [Hin0 Hg0]].
 pose proof (@amemory_slot_contains p model (fst a) (fst state) ac cc retiring ar cr 1 _ _ second c1 (proj1 Hv) Hcore Hs1 Hr Ha1 Hc1) as Hout1.
 destruct Hout1 as [a1 [Hin1 Hg1]].
 pose proof (@amemory_slot_contains p model (fst a) (fst state) ac cc retiring ar cr 2 _ _ third c2 (proj1 Hv) Hcore Hs2 Hr Ha2 Hc2) as Hout2.
 destruct Hout2 as [a2 [Hin2 Hg2]].
 eexists; split.
 - apply in_flat_map. exists ai; split; auto.
   apply in_flat_map. exists a0; split; auto.
   apply in_flat_map. exists a1; split; auto.
   apply in_map; exact Hin2.
 - split; [exact Hnext|]. apply acfg_control_finish_contains; [exact (proj1 Hnext)|].
   eapply collecting_publish_preparation_contains; eauto.
Qed.


Definition memory_retirement_base p state core task next :=
 match memory_cfg_image p (order_pc state) with
 | Some(MemoryCfgOrder _)=>cfg_retirement_base (memory_pipeline_order_image p) state core task
 | Some(MemoryCfgAccess ins)=>match word_memory_effect_of ins with
   | WordLoad rd=>register_write (round_core_registers core) rd (register_read(loop_registers(order_core next)) rd)
   | WordStore _=>round_core_registers core end
 | None=>round_core_registers core end.
Lemma memory_retirement_fields p model state core index task next retired :
 (forall key,(key<15)%nat -> round_core_registers core key=loop_registers(order_core(fst state)) key) ->
 nth_error(machine_round_slot_list(round_core_slots core)) index=Some(RoundActive task) ->
 memory_pipeline_retirement p model state core index=Some(next,retired) ->
 machine_round_retired_registers retired=register_write
   (memory_retirement_base p (fst state) core task (fst next)) R15 (word_wrap(order_pc(fst next))) /\
 machine_round_retired_event retired=RoundRetireObservation(round_core_task_occurrence task)
   (order_pc(fst next))(round_core_task_cache task) /\
 (forall key,(key<15)%nat -> memory_retirement_base p (fst state) core task (fst next) key=
   loop_registers(order_core(fst next)) key).
Proof.
 intros Hcoherent Hslot. unfold memory_pipeline_retirement; rewrite Hslot.
 destruct(machine_round_phase_eqb(round_core_task_phase task) RoundMEM &&
 comparison_retirement_oldest task (round_core_slots core) &&
 Z.eqb(order_pc(fst state))(occurrence_address(round_core_task_occurrence task))); try discriminate.
 destruct(memory_cfg_image p (order_pc(fst state))) as [[ins|ins]|] eqn:Hi; try discriminate.
 - destruct(cfg_retirement (memory_pipeline_order_image p) model (fst state) core index) as [[s r]|] eqn:Hr; try discriminate.
   intro H; inversion H; subst. cbn [fst snd]. unfold memory_retirement_base; rewrite Hi.
   eapply cfg_retirement_fields; eauto.
 - destruct(memory_pipeline_operands_agree ins (round_core_task_operands task)(fst state)); try discriminate.
   destruct(memory_buffered_next (memory_cfg_size p) ins (round_core_task_operands task)(fst state)(snd state)) as [[s mem]|] eqn:Hstep; try discriminate.
   intro H; inversion H; subst. cbn [machine_round_retired_registers machine_round_retired_event fst snd].
   unfold memory_retirement_base; rewrite Hi. split; [reflexivity|]. split; [reflexivity|].
   intros key Hkey. destruct(word_memory_effect_of ins) as [rd|rs] eqn:He.
   + unfold register_write. destruct(Nat.eqb key (register_key rd)) eqn:Hrd.
     * apply Nat.eqb_eq in Hrd; subst key; reflexivity.
     * rewrite Hcoherent; auto. symmetry. eapply memory_buffered_unwritten; [exact Hstep|].
       intros r Hin; unfold memory_write_names in Hin; rewrite He in Hin; destruct Hin as [<-|[]].
       apply Nat.eqb_neq in Hrd; congruence.
   + rewrite Hcoherent; auto. symmetry. eapply memory_buffered_unwritten; [exact Hstep|].
     intros r Hin; unfold memory_write_names in Hin; rewrite He in Hin; contradiction.
Qed.
(* Only private keys of the base file survive architectural publication. A
   load may change its GP destination beyond the pre-state interval. *)
Lemma amemory_commit_private_contains base actual next state :
 order_gamma next state ->
 (forall key,(16<=key)%nat -> interval_gamma(base key)(actual key)) ->
 (forall key,(key<15)%nat -> actual key=loop_registers(order_core state) key) ->
 machine_registers_gamma(acfg_commit_registers base next)
 (register_write actual R15 (word_wrap(order_pc state))).
Proof.
 intros Hv Hprivate Hgp key; unfold acfg_commit_registers,register_write.
 replace(register_key R15) with 15%nat by reflexivity.
 destruct(Nat.eqb key 15) eqn:Hpc.
 - rewrite(branch_pc_same Hv); apply machine_singleton_contains.
 - destruct(key<?15)%nat eqn:Hg.
   + apply Nat.ltb_lt in Hg; rewrite(Hgp key Hg). exact(proj2(proj2(proj1 Hv)) key Hg).
   + apply Hprivate; apply Nat.eqb_neq in Hpc; apply Nat.ltb_ge in Hg; lia.
Qed.
Lemma amemory_retirement_private p model a state ac cc index abst ct next retired :
 order_gamma a (fst state) -> collecting_core_gamma ac cc -> collecting_task_gamma abst ct ->
 nth_error(machine_round_slot_list(round_core_slots cc)) index=Some(RoundActive ct) ->
 memory_pipeline_retirement p model state cc index=Some(next,retired) ->
 forall key,(16<=key)%nat ->
 interval_gamma(acfg_retirement_base(memory_pipeline_order_image p) a ac abst key)
 (memory_retirement_base p (fst state) cc ct (fst next) key).
Proof.
 intros Hv Hcore Htask Hslot Hr key Hkey.
 unfold acfg_retirement_base,memory_retirement_base,cfg_retirement_base; rewrite(branch_pc_same Hv).
 unfold memory_pipeline_order_image.
 destruct(memory_cfg_image p (order_pc(fst state))) as [[ins|ins]|] eqn:Hi.
 - destruct ins as [ins|condition target]; [|exact(collecting_registers_contain _ _ Hcore key)].
   destruct(order_comparison ins); [exact(collecting_registers_contain _ _ Hcore key)|].
   apply machine_commit_contains; [exact(collecting_registers_contain _ _ Hcore)|].
   exact(collecting_task_results_contain _ _ Htask).
 - unfold memory_pipeline_retirement in Hr; rewrite Hslot in Hr.
   destruct(machine_round_phase_eqb(round_core_task_phase ct) RoundMEM &&
   comparison_retirement_oldest ct (round_core_slots cc) &&
   Z.eqb(order_pc(fst state))(occurrence_address(round_core_task_occurrence ct))); try discriminate.
   rewrite Hi in Hr. destruct(memory_pipeline_operands_agree ins (round_core_task_operands ct)(fst state)); try discriminate.
   unfold memory_buffered_next in Hr.
   destruct(word_memory_instruction_admitted ins) eqn:Had; try discriminate.
   destruct(word_memory_effect_of ins) eqn:He; [|exact(collecting_registers_contain _ _ Hcore key)].
   unfold word_memory_instruction_admitted,word_memory_operand in Had; rewrite He in Had.
   apply andb_true_iff in Had as [_ Had]; unfold loop_regular in Had; apply Nat.ltb_lt in Had.
   unfold register_write. assert(E:Nat.eqb key (register_key destination)=false) by (apply Nat.eqb_neq;lia).
   rewrite E; exact(collecting_registers_contain _ _ Hcore key).
 - exact(collecting_registers_contain _ _ Hcore key).
Qed.
Theorem amemory_retirements_contains p model a state ac cc index outputs next retired :
 memory_cfg_admitted p a=true -> memory_cfg_gamma a state -> collecting_core_gamma ac cc ->
 (forall key,(key<15)%nat -> round_core_registers cc key=loop_registers(order_core(fst state)) key) ->
 amemory_retirements p a ac index=RoundCoreSuccess outputs ->
 memory_pipeline_retirement p model state cc index=Some(next,retired) ->
 exists output,In output outputs /\ memory_cfg_gamma(fst output) next /\ collecting_retirement_gamma(snd output) retired.
Proof.
 intros Had Hv Hcore Hcoherent Ha Hc.
 pose proof(memory_pipeline_retirement_architectural _ _ _ _ _ _ _ Hc) as Hstep.
 unfold amemory_retirements in Ha.
 destruct(nth_error(collecting_slot_list(collecting_core_slots ac)) index) as [[reuse|task]|] eqn:Hslot; try discriminate.
 destruct(machine_round_phase_eqb(collecting_task_phase task) RoundMEM &&
 comparison_retirement_oldest
 (MachineRoundTask(collecting_task_occurrence task)(collecting_task_sequential_pc task)(collecting_task_phase task)(fun _=>0%Z)[](fun _=>None))
 (collecting_slots_shape(collecting_core_slots ac)) &&
 Z.eqb(branch_value_pc(fst a))(occurrence_address(collecting_task_occurrence task))); try discriminate.
 destruct(memory_cfg_outputs p a) as [nexts|] eqn:Hnexts; try discriminate.
 inversion Ha; subst outputs.
 destruct(memory_cfg_outputs_contains _ _ _ _ _ Had Hnexts Hv Hstep) as [b [Hin Hb]].
 destruct(@acfg_nth_contains _ _ index _ (collecting_slot_list_contains _ _(collecting_core_slots_contain _ _ Hcore)) Hslot)
 as [slotc [Hslotc Hslotgamma]]. inversion Hslotgamma as [|abst ct Htask]; subst.
 pose proof(@memory_retirement_fields p model state cc index ct next retired Hcoherent Hslotc Hc) as [Hregs [Hevent Hagree]].
 eexists; split; [apply in_map; exact Hin|]. split; [exact Hb|].
 constructor; simpl.
 - rewrite Hregs. apply amemory_commit_private_contains; [exact(proj1 Hb)| |exact Hagree].
   eapply amemory_retirement_private; eauto; exact(proj1 Hv).
 - rewrite Hevent,(branch_pc_same(proj1 Hb)),(collecting_task_occurrence_same _ _ Htask).
   constructor; exact(collecting_task_cache_contains _ _ Htask).
Qed.

Theorem amemory_prepare_contains p parameters a state ac cc outputs published actual :
 memory_cfg_admitted p a=true -> memory_cfg_gamma a state -> collecting_core_gamma ac cc ->
 (forall key, (key < 15)%nat -> round_core_registers cc key = loop_registers (order_core (fst state)) key) ->
 amemory_prepare p parameters a ac = RoundCoreSuccess outputs ->
 memory_pipeline_prepare p parameters state cc = RoundCoreSuccess (published,actual) ->
 exists output, In output outputs /\ memory_cfg_gamma (fst output) published /\ collecting_prepared_gamma (snd output) actual.
Proof.
 intros Had Hv Hcore Hcoherent Ha Hc.
 unfold amemory_prepare in Ha; unfold memory_pipeline_prepare in Hc.
 rewrite(acfg_selected_control_same (memory_pipeline_order_image p) (proj1 Hv) Hcore) in Ha.
 cbn [acfg_shape round_core_slots] in Ha. rewrite(acfg_retiring_same Hcore) in Ha.
 match type of Ha with context[if ?guard then _ else _]=>destruct guard eqn:Hsafea end; try discriminate.
 match type of Hc with context[if ?guard then _ else _]=>destruct guard eqn:Hsafe end; try discriminate.
 destruct(machine_round_find_slot cfg_mem (machine_round_slot_list(round_core_slots cc)) 0) as [index|].
 - destruct(amemory_retirements p a ac index) as [nexts|reason] eqn:Hr; try discriminate.
   destruct(memory_pipeline_retirement p (comparison_round_model(memory_pipeline_order_image p) parameters) state cc index) as [[next retired]|] eqn:Hret; try discriminate.
   destruct(@amemory_retirements_contains p (comparison_round_model(memory_pipeline_order_image p) parameters) a state ac cc index nexts next retired
     Had Hv Hcore Hcoherent Hr Hret) as [[b ar] [Hin [Hb Hrg]]].
   destruct(@acfg_concat_member _ _ _ _ _ _ Ha Hin) as [ys [Hys Hcover]].
   destruct(@amemory_assemble_contains p (comparison_round_model(memory_pipeline_order_image p) parameters) a state ac cc b next
     (Some index)(Some ar)(Some retired)(cfg_selected_control(memory_pipeline_order_image p)(fst state)cc) ys published actual
     Hv Hcore Hb (CollectingSomeRetirementContains _ _ Hrg) Hys Hc) as [output [Hout Hg]].
   exists output; split; auto.
 - eapply amemory_assemble_contains; eauto. constructor.
Qed.

Lemma memory_pipeline_assemble_registers p model state core next retiring retired selected published prepared :
 memory_pipeline_assemble p model state core next retiring retired selected=RoundCoreSuccess(published,prepared) ->
 round_core_registers(machine_round_prepared_after prepared)=
 match retired with Some r=>machine_round_retired_registers r | None=>round_core_registers core end.
Proof.
 unfold memory_pipeline_assemble.
 destruct(match selected,machine_round_reuse_index(round_core_slots core) with
 | None,Some _=>memory_pipeline_issue p model core
 | _,_=>RoundCoreSuccess(MachineRoundIssue(RoundReusable RoundReady)None true(round_core_cache core)(round_core_fetch_pc core)) end); try discriminate.
 destruct(memory_pipeline_slot p model (fst state) core retiring retired 0 (round_core_slot0(round_core_slots core))); try discriminate.
 destruct(memory_pipeline_slot p model (fst state) core retiring retired 1 (round_core_slot1(round_core_slots core))); try discriminate.
 destruct(memory_pipeline_slot p model (fst state) core retiring retired 2 (round_core_slot2(round_core_slots core))); try discriminate.
 intro H; inversion H; subst. destruct selected; reflexivity.
Qed.
Lemma memory_pipeline_retirement_gp_coherent p model state core index next retired :
 (forall key,(key<15)%nat -> round_core_registers core key=loop_registers(order_core(fst state)) key) ->
 memory_pipeline_retirement p model state core index=Some(next,retired) ->
 forall key,(key<15)%nat -> machine_round_retired_registers retired key=loop_registers(order_core(fst next)) key.
Proof.
 intros Hcoherent Hretire.
 destruct(nth_error(machine_round_slot_list(round_core_slots core)) index) as [[reuse|task]|] eqn:Hslot;
 try(unfold memory_pipeline_retirement in Hretire; rewrite Hslot in Hretire; discriminate).
 destruct(@memory_retirement_fields p model state core index task next retired Hcoherent Hslot Hretire) as [Hregs [_ Hagree]].
 intros key Hkey; rewrite Hregs; unfold register_write.
 replace(register_key R15) with 15%nat by reflexivity.
 assert(E:Nat.eqb key 15=false) by (apply Nat.eqb_neq;lia). rewrite E; auto.
Qed.
Theorem memory_pipeline_prepare_preserves_gp_coherence p parameters state core published prepared :
 (forall key,(key<15)%nat -> round_core_registers core key=loop_registers(order_core(fst state)) key) ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess(published,prepared) ->
 forall key,(key<15)%nat ->
 round_core_registers(machine_round_prepared_after prepared) key=loop_registers(order_core(fst published)) key.
Proof.
 intros Hcoherent H; unfold memory_pipeline_prepare in H.
 match type of H with context[if ?guard then _ else _]=>destruct guard end; try discriminate.
 destruct(machine_round_find_slot cfg_mem (machine_round_slot_list(round_core_slots core)) 0) as [index|].
 - destruct(memory_pipeline_retirement p (comparison_round_model(memory_pipeline_order_image p)parameters) state core index) as [[next retired]|] eqn:Hretire; try discriminate.
   pose proof(memory_pipeline_assemble_architecture _ _ _ _ _ _ _ _ _ _ H) as E; subst published.
   rewrite(@memory_pipeline_assemble_registers p _ state core next (Some index)(Some retired) _ next prepared H).
   eapply memory_pipeline_retirement_gp_coherent; eauto.
 - pose proof(memory_pipeline_assemble_architecture _ _ _ _ _ _ _ _ _ _ H) as E; subst published.
   rewrite(@memory_pipeline_assemble_registers p _ state core state None None _ state prepared H); exact Hcoherent.
Qed.
