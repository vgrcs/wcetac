(* SPDX-License-Identifier: BSD-3-Clause
   Unified concrete round extension, reusing task phases, three storage slots,
   arbitration and simultaneous publication. No data-cache model is introduced:
   the declared Harvard profile caches instruction fetches only. This executable
   transition has collecting containment in MemoryPipelineCollectingSound;
   full WCET acceptance remains a separate composition obligation. *)
From Stdlib Require Import List Bool ZArith Lia.
From WcetProof Require Import RegisterIdentity Word32 WordMemory CacheLRU MachineInstructions MachineRetirement
 AssemblyValueSemantics AssemblyOrderSemantics AssemblyWordMemory AssemblyMemoryCFG MemoryPipelineEffects
 MachineRoundCore ComparisonRound MachineComparisonCommit BranchFlagDependencies BranchControlEffects
 CfgRound.
Import ListNotations.
Definition memory_pipeline_order_image p pc := match memory_cfg_image p pc with
 | Some(MemoryCfgOrder ins)=>Some ins | _=>None end.
Definition memory_pipeline_keys ins := match ins with
 | MemoryCfgOrder ordinary=>comparison_round_keys ordinary
 | MemoryCfgAccess access=>if word_memory_instruction_admitted access
   then Some(machine_register_keys (memory_reservation_names access)) else None end.
Definition memory_pipeline_supported ins := match ins with
 | MemoryCfgOrder ordinary=>comparison_round_fetch_supported ordinary
 | MemoryCfgAccess access=>word_memory_instruction_admitted access end.
Definition memory_pipeline_reservations p slot := match slot with
 | RoundReusable _=>Some [] | RoundActive task=>match round_core_task_phase task with
   | RoundEX | RoundMEM=>match memory_cfg_image p (occurrence_address(round_core_task_occurrence task)) with
     | Some ins=>memory_pipeline_keys ins | None=>None end
   | _=>Some [] end end.
Definition memory_pipeline_clear p core keys :=
 forallb (fun slot=>match memory_pipeline_reservations p slot with
 | None=>false | Some occupied=>forallb (fun key=>negb(existsb(Nat.eqb key)occupied)) keys end)
 (machine_round_slot_list(round_core_slots core)).
Definition memory_pipeline_flags_clear p selected core :=
 forallb (fun slot=>match slot with RoundReusable _=>true | RoundActive task=>
 let occurrence:=round_core_task_occurrence task in
 if (occurrence_number occurrence <? selected)%nat then
 match memory_cfg_image p (occurrence_address occurrence) with
 | Some(MemoryCfgOrder ins)=>negb(order_writes_flags ins)
 | Some(MemoryCfgAccess _)=>true | None=>false end else true end)
 (machine_round_slot_list(round_core_slots core)).
Definition memory_pipeline_issue p model core :=
 let occurrence:=InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core) in
 match memory_cfg_image p (round_core_fetch_pc core) with
 | None=>RoundCoreSuccess(MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core))
 | Some ins=>match occurrence_pc(Some occurrence) with
   | PcUnknown _=>RoundCoreUnknown RoundUnsupportedAddress
   | PcOperand sequential=>if memory_pipeline_supported ins then
     let hit:=cache_hit (round_core_cache core) (round_core_fetch_pc core) in
     let post:=cache_concrete_access Z.eq_dec (round_core_model_capacity model) (fun pc:Z=>pc)
       (round_core_cache core) (round_core_fetch_pc core) in
     RoundCoreSuccess(MachineRoundIssue
       (RoundActive(MachineRoundTask occurrence sequential (if hit then RoundDI else RoundMissFI)
         (machine_round_capture core occurrence) [] post)) (Some occurrence) hit post sequential)
     else RoundCoreUnknown RoundUnsupportedInstruction end end.
Definition memory_pipeline_branch p state core decode index task :=
 match round_core_task_phase task with
 | RoundMissFI=>RoundCoreSuccess(MachineRoundSlotOutput (RoundActive(machine_round_task_phase_set task RoundDI)) None)
 | RoundDI=>if machine_round_chosen decode index && memory_pipeline_flags_clear p
   (occurrence_number(round_core_task_occurrence task)) core then
   match branch_decode_effect (memory_pipeline_order_image p) (round_core_task_occurrence task) state with
   | Some(_,next)=>RoundCoreSuccess(MachineRoundSlotOutput
     (RoundActive(MachineRoundTask (round_core_task_occurrence task) (round_core_task_sequential_pc task)
       RoundEX (machine_round_capture core (round_core_task_occurrence task)) [(R15,order_pc next)] (round_core_task_cache task))) None)
   | None=>RoundCoreUnknown RoundUnsupportedInstruction end
   else RoundCoreSuccess(MachineRoundSlotOutput (RoundActive task) None)
 | RoundEX=>RoundCoreSuccess(MachineRoundSlotOutput (RoundActive(machine_round_task_phase_set task RoundMEM)) None)
 | RoundMEM=>RoundCoreUnknown RoundSimultaneousRetirement end.
Definition memory_pipeline_other_slot p model state core index slot := match slot with
 | RoundReusable _=>RoundCoreSuccess(MachineRoundSlotOutput slot None)
 | RoundActive task=>match memory_cfg_image p (occurrence_address(round_core_task_occurrence task)) with
   | None=>RoundCoreUnknown RoundMissingInstruction
   | Some(MemoryCfgOrder (OrderBranch _ _))=>memory_pipeline_branch p state core
     (machine_round_decode_index(round_core_slots core)) index task
   | Some ins=>match memory_pipeline_keys ins with
     | None=>RoundCoreUnknown RoundUnsupportedInstruction
     | Some keys=>match round_core_task_phase task with
       | RoundDI=>RoundCoreSuccess(MachineRoundSlotOutput
         (if machine_round_chosen (machine_round_decode_index(round_core_slots core)) index && memory_pipeline_clear p core keys
          then RoundActive(machine_round_task_decoded core task) else slot) None)
       | RoundMEM=>RoundCoreUnknown RoundSimultaneousRetirement
       | _=>match ins with
         | MemoryCfgOrder (OrderBase ordinary)=>comparison_round_base_stage
           (memory_pipeline_order_image p) model core None index task ordinary
         | MemoryCfgOrder (OrderBranch _ _)=>RoundCoreUnknown RoundUnsupportedInstruction
         | MemoryCfgAccess _=>match round_core_task_phase task with
           | RoundMissFI=>RoundCoreSuccess(MachineRoundSlotOutput (RoundActive(machine_round_task_phase_set task RoundDI)) None)
           | RoundEX=>RoundCoreSuccess(MachineRoundSlotOutput (RoundActive(machine_round_task_executed task [])) None)
           | _=>RoundCoreUnknown RoundInvalidTask end end end end end end.
Definition memory_pipeline_operands_agree ins snapshot state :=
 forallb (fun r=>Z.eqb (register_read snapshot r) (register_read(loop_registers(order_core state)) r)) (memory_read_names ins).
Lemma memory_pipeline_operands_agree_sound ins snapshot state :
 memory_pipeline_operands_agree ins snapshot state=true -> memory_operand_agreement ins snapshot state.
Proof.
 intros H r Hin. unfold memory_pipeline_operands_agree in H.
 apply forallb_forall with (x:=r) in H; [apply Z.eqb_eq;exact H|exact Hin].
Qed.
(* Publish only the actual destination into the current core register file.
   Architectural GP coherence does not equate private register slots. *)
Definition memory_pipeline_commit ins core next :=
 let registers:=match word_memory_effect_of ins with
 | WordLoad rd=>register_write (round_core_registers core) rd (register_read (loop_registers(order_core next)) rd)
 | WordStore _=>round_core_registers core end in
 register_write registers R15 (word_wrap(order_pc next)).
Definition memory_pipeline_retirement p model state core index :=
 match nth_error (machine_round_slot_list(round_core_slots core)) index with
 | Some(RoundActive task)=>if machine_round_phase_eqb (round_core_task_phase task) RoundMEM &&
   comparison_retirement_oldest task (round_core_slots core) &&
   Z.eqb (order_pc(fst state)) (occurrence_address(round_core_task_occurrence task)) then
   match memory_cfg_image p (order_pc(fst state)) with
   | Some(MemoryCfgOrder _)=>option_map (fun result=>((fst result,snd state),snd result))
     (cfg_retirement (memory_pipeline_order_image p) model (fst state) core index)
   | Some(MemoryCfgAccess ins)=>if memory_pipeline_operands_agree ins (round_core_task_operands task) (fst state) then
     match memory_buffered_next (memory_cfg_size p) ins (round_core_task_operands task) (fst state) (snd state) with
     | None=>None | Some(next,mem)=>Some((next,mem),MachineRoundRetirement
       (memory_pipeline_commit ins core next)
       (RoundRetireObservation (round_core_task_occurrence task) (order_pc next) (round_core_task_cache task))) end
     else None
   | None=>None end else None
 | _=>None end.
Definition memory_pipeline_slot p model state core retiring retired index slot :=
 if machine_round_chosen retiring index then
 RoundCoreSuccess(MachineRoundSlotOutput (RoundReusable RoundOldDone) retired)
 else memory_pipeline_other_slot p model state core index slot.
Definition memory_pipeline_assemble p model (state:memory_cfg_state) core (next:memory_cfg_state) retiring retired selected :=
 let chosen:=machine_round_reuse_index(round_core_slots core) in
 let issue:=match selected,chosen with None,Some _=>memory_pipeline_issue p model core
 | _,_=>RoundCoreSuccess(MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end in
 match issue with RoundCoreUnknown reason=>RoundCoreUnknown reason
 | RoundCoreSuccess fresh=>match
 memory_pipeline_slot p model (fst state) core retiring retired 0 (round_core_slot0(round_core_slots core)),
 memory_pipeline_slot p model (fst state) core retiring retired 1 (round_core_slot1(round_core_slots core)),
 memory_pipeline_slot p model (fst state) core retiring retired 2 (round_core_slot2(round_core_slots core)) with
 | RoundCoreSuccess a,RoundCoreSuccess b,RoundCoreSuccess c=>RoundCoreSuccess(next,
   cfg_control_finish selected retiring (fst next)
   (machine_round_publish_preparation model core chosen fresh a b c retired))
 | RoundCoreUnknown reason,_,_ | _,RoundCoreUnknown reason,_ | _,_,RoundCoreUnknown reason=>RoundCoreUnknown reason end end.
Definition memory_pipeline_prepare p parameters state core :=
 let model:=comparison_round_model (memory_pipeline_order_image p) parameters in
 let selected:=cfg_selected_control (memory_pipeline_order_image p) (fst state) core in
 let safe:=match selected with None=>true | Some index=>
 match nth_error (machine_round_slot_list(round_core_slots core)) index with
 | Some(RoundActive task)=>comparison_retirement_oldest task (round_core_slots core) | _=>false end end in
 if safe then
 let retiring:=machine_round_find_slot cfg_mem (machine_round_slot_list(round_core_slots core)) 0 in
 match retiring with
 | None=>memory_pipeline_assemble p model state core state None None selected
 | Some index=>match memory_pipeline_retirement p model state core index with
   | Some(next,retired)=>memory_pipeline_assemble p model state core next retiring (Some retired) selected
   | None=>RoundCoreUnknown RoundInvalidTask end end
 else RoundCoreUnknown RoundInvalidTask.
Lemma memory_pipeline_order_step p ins state next memory :
 memory_cfg_image p (order_pc state)=Some(MemoryCfgOrder ins) ->
 order_step (memory_pipeline_order_image p) state next ->
 memory_cfg_next p (state,memory)=Some(next,memory).
Proof.
 intros Hi Hstep. unfold order_step,order_next,memory_pipeline_order_image in Hstep; rewrite Hi in Hstep.
 unfold memory_cfg_next; cbn [fst snd]; rewrite Hi. unfold order_next.
 destruct ins; rewrite Hstep; reflexivity.
Qed.
Theorem memory_pipeline_retirement_architectural p model state core index next retired :
 memory_pipeline_retirement p model state core index=Some(next,retired) ->
 memory_cfg_next p state=Some next.
Proof.
 unfold memory_pipeline_retirement.
 destruct (nth_error (machine_round_slot_list(round_core_slots core)) index) as [[reuse|task]|]; try discriminate.
 destruct (machine_round_phase_eqb (round_core_task_phase task) RoundMEM &&
 comparison_retirement_oldest task (round_core_slots core) &&
 Z.eqb (order_pc(fst state)) (occurrence_address(round_core_task_occurrence task))); [|discriminate].
 destruct (memory_cfg_image p (order_pc(fst state))) as [[ins|ins]|] eqn:Hi; try discriminate.
 - destruct (cfg_retirement (memory_pipeline_order_image p) model (fst state) core index) as [[next0 retired0]|] eqn:Hr; [|discriminate].
   intro H; inversion H; subst. destruct state as [s memory]; cbn in *.
   eapply memory_pipeline_order_step; [exact Hi|]. eapply cfg_retirement_architectural; exact Hr.
 - destruct (memory_pipeline_operands_agree ins (round_core_task_operands task) (fst state)) eqn:Hagree; [|discriminate].
   apply memory_pipeline_operands_agree_sound in Hagree.
   rewrite (memory_buffered_architectural _ _ _ _ _ Hagree).
   destruct (word_memory_next (memory_cfg_size p) ins (fst state) (snd state)) as [[s memory]|] eqn:Hnext; [|discriminate].
   intro H; inversion H; subst. destruct state as [s0 mem0]. cbn in Hi,Hnext |- *. unfold memory_cfg_next; cbn. rewrite Hi; exact Hnext.
Qed.
Theorem memory_pipeline_assemble_architecture p model state core next retiring retired selected published prepared :
 memory_pipeline_assemble p model state core next retiring retired selected=RoundCoreSuccess(published,prepared) -> published=next.
Proof.
 unfold memory_pipeline_assemble.
 destruct (match selected,machine_round_reuse_index(round_core_slots core) with
 |None,Some _=>memory_pipeline_issue p model core
 |_,_=>RoundCoreSuccess(MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end); try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 0 (round_core_slot0(round_core_slots core))); try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 1 (round_core_slot1(round_core_slots core))); try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 2 (round_core_slot2(round_core_slots core))); try discriminate.
 intro H; inversion H; reflexivity.
Qed.
Theorem memory_pipeline_prepare_architectural p parameters state core published prepared :
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess(published,prepared) ->
 published=state \/ memory_cfg_next p state=Some published.
Proof.
 unfold memory_pipeline_prepare.
 destruct (match cfg_selected_control (memory_pipeline_order_image p) (fst state) core with
 |None=>true |Some index=>match nth_error(machine_round_slot_list(round_core_slots core)) index with
 |Some(RoundActive task)=>comparison_retirement_oldest task (round_core_slots core) | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list(round_core_slots core)) 0) as [index|].
 - destruct (memory_pipeline_retirement p (comparison_round_model (memory_pipeline_order_image p) parameters) state core index) as [[next retired]|] eqn:Hr; [|discriminate].
   intro H. apply memory_pipeline_assemble_architecture in H; subst published. right.
   eapply memory_pipeline_retirement_architectural; exact Hr.
 - intro H; left; eapply memory_pipeline_assemble_architecture; exact H.
Qed.
Theorem memory_pipeline_clear_disjoint p core keys slot occupied key other :
 memory_pipeline_clear p core keys=true -> In slot (machine_round_slot_list(round_core_slots core)) ->
 memory_pipeline_reservations p slot=Some occupied -> In key keys -> In other occupied -> key<>other.
Proof.
 unfold memory_pipeline_clear; intros H Hslot Hoccupied Hkey Hother Heq; subst other.
 apply forallb_forall with (x:=slot) in H; [|exact Hslot]. rewrite Hoccupied in H.
 apply forallb_forall with (x:=key) in H; [|exact Hkey]. apply negb_true_iff in H.
 assert (Hex:existsb (Nat.eqb key) occupied=true).
 { apply existsb_exists; exists key; split; [exact Hother|apply Nat.eqb_refl]. }
 congruence.
Qed.
Lemma memory_pipeline_named_key names r : In r names -> In (register_key r) (machine_register_keys names).
Proof. intro H; unfold machine_register_keys; apply nodup_In; apply in_map; exact H. Qed.
Theorem memory_pipeline_clear_protects_memory_reads p core reader task writer :
 memory_pipeline_clear p core (machine_register_keys(memory_reservation_names reader))=true ->
 In (RoundActive task) (machine_round_slot_list(round_core_slots core)) ->
 memory_cfg_image p (occurrence_address(round_core_task_occurrence task))=Some(MemoryCfgAccess writer) ->
 word_memory_instruction_admitted writer=true ->
 (round_core_task_phase task=RoundEX \/ round_core_task_phase task=RoundMEM) ->
 forall w r,In w (memory_write_names writer) -> In r (memory_read_names reader) -> register_key w<>register_key r.
Proof.
 intros Hclear Hslot Hsource Had Hphase w r Hw Hr Heq.
 assert (Hoccupied:memory_pipeline_reservations p (RoundActive task)=
 Some(machine_register_keys(memory_reservation_names writer))).
 { unfold memory_pipeline_reservations; destruct Hphase as [Hphase|Hphase]; rewrite Hphase,Hsource;
   unfold memory_pipeline_keys; rewrite Had; reflexivity. }
 pose proof (memory_pipeline_clear_disjoint p core _ _ _ (register_key r) (register_key w)
 Hclear Hslot Hoccupied) as Hdisjoint.
 apply Hdisjoint.
 - apply memory_pipeline_named_key; unfold memory_reservation_names; apply in_or_app; left;exact Hr.
 - apply memory_pipeline_named_key; unfold memory_reservation_names; apply in_or_app; right;exact Hw.
 - symmetry;exact Heq.
Qed.
Theorem memory_pipeline_commit_private ins core next key :
 word_memory_instruction_admitted ins=true -> (16<=key)%nat ->
 memory_pipeline_commit ins core next key=round_core_registers core key.
Proof.
 intros Had Hkey. unfold memory_pipeline_commit,register_write.
 assert (Hpc:Nat.eqb key (register_key R15)=false) by (apply Nat.eqb_neq;cbn;lia).
 rewrite Hpc. destruct (word_memory_effect_of ins) eqn:He; [|reflexivity].
 unfold word_memory_instruction_admitted,word_memory_operand in Had; rewrite He in Had.
 apply andb_true_iff in Had as [_ Hr]. unfold loop_regular in Hr; apply Nat.ltb_lt in Hr.
 assert (Hrd:Nat.eqb key (register_key destination)=false) by (apply Nat.eqb_neq;lia).
 rewrite Hrd;reflexivity.
Qed.
