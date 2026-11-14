(* SPDX-License-Identifier: BSD-3-Clause
   Register frames at memory-aware retirement. Data memory changes do not
   overwrite unrelated architectural or buffered registers. *)
From Stdlib Require Import List Bool ZArith Lia.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions
 AssemblyValueSemantics AssemblyOrderSemantics AssemblyWordMemory AssemblyMemoryCFG
 MachineRoundCore ComparisonRound CfgRound CfgOperandProtection CfgResourceSeparation
 MemoryPipelineEffects MemoryPipelineRound MemoryPipelineCollectingSound.
Import ListNotations.
Lemma memory_cfg_dependency_frame p state next ins occupied key :
 memory_cfg_image p (order_pc(fst state))=Some ins -> memory_pipeline_keys ins=Some occupied ->
 memory_cfg_next p state=Some next -> ~In key occupied ->
 loop_registers(order_core(fst next)) key=loop_registers(order_core(fst state)) key.
Proof.
 intros Hi Hkeys Hstep Hfree; unfold memory_cfg_next in Hstep; rewrite Hi in Hstep.
 destruct ins as [ordinary|access].
 - destruct(order_next (fun _=>Some ordinary)(fst state)) as [after|] eqn:Hnext; try discriminate.
   inversion Hstep; subst; cbn [fst snd].
   exact(@cfg_order_dependency_frame (fun _=>Some ordinary) (fst state) after ordinary occupied key eq_refl Hkeys Hnext Hfree).
 - unfold word_memory_next in Hstep.
   destruct(word_memory_instruction_admitted access) eqn:Had; try discriminate.
   destruct(WordMemory.checked_word_index _ _ _); try discriminate.
   destruct(word_memory_effect_of access) as [rd|rs] eqn:He; inversion Hstep; subst; [|reflexivity].
   cbn [fst order_core loop_registers memory_state_load]; unfold register_write.
   destruct(Nat.eqb key (register_key rd)) eqn:Hr; [|reflexivity].
   apply Nat.eqb_eq in Hr; subst key; exfalso; apply Hfree.
   unfold memory_pipeline_keys in Hkeys; rewrite Had in Hkeys; inversion Hkeys; subst occupied.
   apply memory_pipeline_named_key; unfold memory_reservation_names,memory_write_names;
   rewrite He; apply in_or_app; right; left; reflexivity.
Qed.
Lemma memory_retirement_source p model state core index next retired :
 memory_pipeline_retirement p model state core index=Some(next,retired) ->
 exists task,nth_error(machine_round_slot_list(round_core_slots core)) index=Some(RoundActive task) /\
 round_core_task_phase task=RoundMEM /\ order_pc(fst state)=occurrence_address(round_core_task_occurrence task).
Proof.
 unfold memory_pipeline_retirement.
 destruct(nth_error(machine_round_slot_list(round_core_slots core)) index) as [[reuse|task]|] eqn:Hslot; try discriminate.
 destruct(machine_round_phase_eqb(round_core_task_phase task) RoundMEM &&
 MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core) &&
 Z.eqb(order_pc(fst state))(occurrence_address(round_core_task_occurrence task))) eqn:Hg; try discriminate.
 intros _; apply andb_true_iff in Hg as [Hg Hpc]; apply andb_true_iff in Hg as [Hp _]; apply Z.eqb_eq in Hpc.
 exists task; split; [reflexivity|]. split; [|exact Hpc].
 destruct(round_core_task_phase task); discriminate || reflexivity.
Qed.
Theorem memory_retirement_dependency_frame p model state core index next retired keys key :
 (forall k,(k<15)%nat -> round_core_registers core k=loop_registers(order_core(fst state)) k) ->
 memory_pipeline_clear p core keys=true -> In key keys -> (key<15)%nat ->
 memory_pipeline_retirement p model state core index=Some(next,retired) ->
 machine_round_retired_registers retired key=round_core_registers core key.
Proof.
 intros Hcoherent Hclear Hkey Hgp Hr.
 destruct(memory_retirement_source _ _ _ _ _ _ _ Hr) as [task [Hslot [Hphase Hpc]]].
 assert(Hin:In(RoundActive task)(machine_round_slot_list(round_core_slots core))) by(eapply nth_error_In;exact Hslot).
 pose proof Hclear as Hchecked; unfold memory_pipeline_clear in Hchecked.
 apply forallb_forall with(x:=RoundActive task) in Hchecked; auto.
 unfold memory_pipeline_reservations in Hchecked; rewrite Hphase in Hchecked.
 destruct(memory_cfg_image p (occurrence_address(round_core_task_occurrence task))) as [ins|] eqn:Hi; try discriminate.
 destruct(memory_pipeline_keys ins) as [occupied|] eqn:Hkeys; try discriminate.
 assert(Hfree:~In key occupied).
 { intro Hbad. eapply memory_pipeline_clear_disjoint; eauto.
   unfold memory_pipeline_reservations; rewrite Hphase,Hi,Hkeys; reflexivity. }
 rewrite(@memory_pipeline_retirement_gp_coherent p model state core index next retired Hcoherent Hr key Hgp),Hcoherent by exact Hgp.
 eapply (@memory_cfg_dependency_frame p state next ins occupied key).
 - setoid_rewrite Hpc; exact Hi.
 - exact Hkeys.
 -
 eapply memory_pipeline_retirement_architectural; exact Hr.
 - exact Hfree.
Qed.
Theorem memory_prepare_clear_frame p parameters state core published prepared keys key :
 (forall k,(k<15)%nat -> round_core_registers core k=loop_registers(order_core(fst state)) k) ->
 memory_pipeline_clear p core keys=true -> In key keys -> (key<15)%nat ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess(published,prepared) ->
 round_core_registers(machine_round_prepared_after prepared) key=round_core_registers core key.
Proof.
 intros Hcoherent Hclear Hkey Hgp H; unfold memory_pipeline_prepare in H.
 match type of H with context[if ?guard then _ else _]=>destruct guard end; try discriminate.
 destruct(machine_round_find_slot cfg_mem (machine_round_slot_list(round_core_slots core)) 0) as [index|].
 - destruct(memory_pipeline_retirement p (comparison_round_model(memory_pipeline_order_image p)parameters) state core index) as [[next retired]|] eqn:Hr; try discriminate.
   rewrite(@memory_pipeline_assemble_registers p _ state core next (Some index)(Some retired) _ published prepared H).
   eapply memory_retirement_dependency_frame; eauto.
 - rewrite(@memory_pipeline_assemble_registers p _ state core state None None _ published prepared H); reflexivity.
Qed.

From WcetProof Require Import MemoryPipelineResources MemoryPipelineProgress.
Lemma memory_cfg_untracked_frame p state next ins key :
 memory_cfg_image p (order_pc(fst state))=Some ins -> memory_pipeline_keys ins=None ->
 memory_cfg_next p state=Some next ->
 loop_registers(order_core(fst next)) key=loop_registers(order_core(fst state)) key.
Proof.
 intros Hi Hkeys Hnext; unfold memory_cfg_next in Hnext; rewrite Hi in Hnext.
 destruct ins as [ordinary|access].
 - destruct(order_next (fun _=>Some ordinary)(fst state)) as [after|] eqn:Hn; try discriminate.
   inversion Hnext; subst; cbn [fst snd].
   exact(@cfg_order_untracked_frame (fun _=>Some ordinary)(fst state)after ordinary key eq_refl Hkeys Hn).
 - unfold memory_pipeline_keys in Hkeys; unfold word_memory_next in Hnext.
   destruct(word_memory_instruction_admitted access); discriminate.
Qed.
Lemma memory_retirement_separated_frame p parameters state core index next retired executing ins keys key :
 (forall k,(k<15)%nat -> round_core_registers core k=loop_registers(order_core(fst state)) k) ->
 memory_resources_separated p core ->
 In(RoundActive executing)(machine_round_slot_list(round_core_slots core)) ->
 round_core_task_phase executing=RoundEX ->
 memory_cfg_image p (occurrence_address(round_core_task_occurrence executing))=Some ins -> memory_is_data ins=true ->
 memory_pipeline_keys ins=Some keys -> In key keys -> (key<15)%nat ->
 memory_pipeline_retirement p (comparison_round_model(memory_pipeline_order_image p)parameters) state core index=Some(next,retired) ->
 machine_round_retired_registers retired key=round_core_registers core key.
Proof.
 intros Hcoherent Hsep Hexin Hex Hi Hd Hkeys Hkey Hgp Hr.
 destruct(memory_retirement_source _ _ _ _ _ _ _ Hr) as [pending [Hslot [Hmem Hpc]]].
 pose proof(memory_pipeline_retirement_architectural _ _ _ _ _ _ _ Hr) as Hnext.
 assert(Hlookup:exists writer,memory_cfg_image p (order_pc(fst state))=Some writer).
 { unfold memory_cfg_next in Hnext; destruct(memory_cfg_image p (order_pc(fst state))) eqn:Himage; [eauto|].
   setoid_rewrite Himage in Hnext; discriminate. }
 destruct Hlookup as [writer Hlookup].
 rewrite(@memory_pipeline_retirement_gp_coherent p _ state core index next retired Hcoherent Hr key Hgp),Hcoherent by exact Hgp.
 destruct(memory_pipeline_keys writer) as [occupied|] eqn:Hoccupied.
 - eapply (@memory_cfg_dependency_frame p state next writer occupied key); [exact Hlookup|exact Hoccupied|exact Hnext|].
   eapply(Hsep executing pending ins writer keys occupied); eauto.
   + eapply nth_error_In; exact Hslot.
   + rewrite <- Hpc; exact Hlookup.
 - eapply (@memory_cfg_untracked_frame p state next writer key); eauto.
Qed.
Theorem memory_prepare_ex_frame p parameters state core published prepared executing ins keys key :
 (forall k,(k<15)%nat -> round_core_registers core k=loop_registers(order_core(fst state)) k) ->
 memory_resources_separated p core ->
 In(RoundActive executing)(machine_round_slot_list(round_core_slots core)) -> round_core_task_phase executing=RoundEX ->
 memory_cfg_image p (occurrence_address(round_core_task_occurrence executing))=Some ins -> memory_is_data ins=true ->
 memory_pipeline_keys ins=Some keys -> In key keys -> (key<15)%nat ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess(published,prepared) ->
 round_core_registers(machine_round_prepared_after prepared) key=round_core_registers core key.
Proof.
 intros Hcoherent Hsep Hexin Hex Hi Hd Hkeys Hkey Hgp H; unfold memory_pipeline_prepare in H.
 match type of H with context[if ?guard then _ else _]=>destruct guard end; try discriminate.
 destruct(machine_round_find_slot cfg_mem (machine_round_slot_list(round_core_slots core)) 0) as [index|].
 - destruct(memory_pipeline_retirement p (comparison_round_model(memory_pipeline_order_image p)parameters) state core index) as [[next retired]|] eqn:Hr; try discriminate.
   rewrite(@memory_pipeline_assemble_registers p _ state core next (Some index)(Some retired) _ published prepared H).
   eapply memory_retirement_separated_frame; eauto.
 - rewrite(@memory_pipeline_assemble_registers p _ state core state None None _ published prepared H); reflexivity.
Qed.
Definition memory_operands_current p core := forall task ins keys,
 In(RoundActive task)(machine_round_slot_list(round_core_slots core)) ->
 (round_core_task_phase task=RoundEX \/ round_core_task_phase task=RoundMEM) ->
 memory_cfg_image p (occurrence_address(round_core_task_occurrence task))=Some ins -> memory_is_data ins=true ->
 memory_pipeline_keys ins=Some keys -> forall key,In key keys -> (key<15)%nat ->
 round_core_task_operands task key=round_core_registers core key.
Theorem memory_prepare_preserves_operands p parameters state core published prepared :
 (forall k,(k<15)%nat -> round_core_registers core k=loop_registers(order_core(fst state)) k) ->
 memory_resources_separated p core -> memory_operands_current p core ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess(published,prepared) ->
 memory_operands_current p (machine_round_prepared_after prepared).
Proof.
 intros Hcoherent Hsep Hcurrent Hstep task ins keys Hin Hlate Hi Hd Hkeys key Hkey Hgp.
 pose proof(memory_prepare_resource_origins _ _ _ _ _ _ Hstep) as Horig; rewrite Forall_forall in Horig.
 destruct(Horig (RoundActive task) Hin Hlate) as [before [Hbefore [[Hocc [Hdi [Hmem Hoperands]]] Hdecode]]].
 destruct Hlate as [Hex|Hmemtask].
 - destruct(Hdecode ins keys Hex Hi Hd Hkeys) as [Hclear Hcapture].
   rewrite Hcapture,cfg_capture_regular by exact Hgp.
   symmetry; eapply memory_prepare_clear_frame; eauto.
 - rewrite(Hoperands Hmemtask).
   assert(Hbeforei:memory_cfg_image p (occurrence_address(round_core_task_occurrence before))=Some ins).
   { rewrite <- Hocc; exact Hi. }
   rewrite(Hcurrent before ins keys Hbefore (or_introl(Hmem Hmemtask)) Hbeforei Hd Hkeys key Hkey Hgp).
   symmetry; eapply memory_prepare_ex_frame; eauto.
Qed.

From Stdlib Require Import Relation_Operators.
Definition memory_operand_invariant p (s:memory_cfg_state*machine_round_core) :=
 (forall key,(key<15)%nat -> round_core_registers(snd s) key=loop_registers(order_core(fst(fst s))) key) /\
 memory_resources_separated p (snd s) /\ memory_operands_current p (snd s).
Definition memory_successful_step p parameters (before after:memory_cfg_state*machine_round_core) :=
 exists prepared,memory_pipeline_prepare p parameters (fst before)(snd before)=RoundCoreSuccess(fst after,prepared) /\
 snd after=machine_round_prepared_after prepared.
Theorem memory_step_preserves_operand_invariant p parameters before after :
 memory_operand_invariant p before -> memory_successful_step p parameters before after -> memory_operand_invariant p after.
Proof.
 intros [Hcoherent [Hsep Hcurrent]][prepared [Hstep Hafter]]; unfold memory_operand_invariant; rewrite Hafter.
 split; [eapply memory_pipeline_prepare_preserves_gp_coherence; eauto|].
 split; [eapply memory_prepare_establishes_resource_separation|eapply memory_prepare_preserves_operands]; eauto.
Qed.
Theorem memory_prefix_operand_invariant p parameters before after :
 clos_refl_trans _ (memory_successful_step p parameters) before after ->
 memory_operand_invariant p before -> memory_operand_invariant p after.
Proof.
 intro H; induction H; auto. intro Hi; eapply memory_step_preserves_operand_invariant; eauto.
Qed.
Theorem memory_initial_operand_invariant p model file entry zero signed unsigned memory :
 memory_operand_invariant p
 ((OrderState(LoopState entry file zero)signed unsigned,memory),machine_round_initial model file entry).
Proof.
 split; [reflexivity|]; split.
 - intros executing pending ins writer keys occupied Hin; simpl in Hin; intuition discriminate.
 - intros task ins keys Hin; simpl in Hin; intuition discriminate.
Qed.
Lemma memory_read_regular ins r : word_memory_instruction_admitted ins=true -> In r(memory_read_names ins) -> loop_regular r=true.
Proof.
 unfold word_memory_instruction_admitted; rewrite andb_true_iff; intros [Hbase Hop] Hin.
 unfold memory_read_names in Hin; destruct Hin as [<-|Hin]; [exact Hbase|].
 destruct(word_memory_effect_of ins) eqn:He; [contradiction|].
 destruct Hin as [<-|[]]; unfold word_memory_operand in Hop; rewrite He in Hop; exact Hop.
Qed.
Theorem memory_operand_invariant_agreement p state core task ins :
 memory_operand_invariant p (state,core) ->
 In(RoundActive task)(machine_round_slot_list(round_core_slots core)) ->
 (round_core_task_phase task=RoundEX \/ round_core_task_phase task=RoundMEM) ->
 memory_cfg_image p (occurrence_address(round_core_task_occurrence task))=Some(MemoryCfgAccess ins) ->
 word_memory_instruction_admitted ins=true ->
 memory_operand_agreement ins (round_core_task_operands task)(fst state).
Proof.
 intros [Hcoherent [Hsep Hcurrent]] Hin Hlate Hi Had r Hr.
 pose proof(memory_read_regular _ _ Had Hr) as Hregular.
 unfold loop_regular in Hregular; apply Nat.ltb_lt in Hregular.
 unfold register_read; rewrite <- Hcoherent by exact Hregular.
 eapply(Hcurrent task (MemoryCfgAccess ins)(machine_register_keys(memory_reservation_names ins))); eauto.
 - unfold memory_pipeline_keys; rewrite Had; reflexivity.
 - apply memory_pipeline_named_key; unfold memory_reservation_names; apply in_or_app; left; exact Hr.
Qed.
Corollary memory_initialized_operand_agreement p parameters model file entry zero signed unsigned memory after task ins :
 clos_refl_trans _ (memory_successful_step p parameters)
 ((OrderState(LoopState entry file zero)signed unsigned,memory),machine_round_initial model file entry) after ->
 In(RoundActive task)(machine_round_slot_list(round_core_slots(snd after))) ->
 (round_core_task_phase task=RoundEX \/ round_core_task_phase task=RoundMEM) ->
 memory_cfg_image p (occurrence_address(round_core_task_occurrence task))=Some(MemoryCfgAccess ins) ->
 word_memory_instruction_admitted ins=true ->
 memory_operand_agreement ins (round_core_task_operands task)(fst(fst after)).
Proof.
 intros Hprefix Hin Hlate Hi Had; destruct after as [state core]; cbn in *.
 eapply memory_operand_invariant_agreement; eauto.
 eapply memory_prefix_operand_invariant; [exact Hprefix|apply memory_initial_operand_invariant].
 exact Hin.
Qed.
