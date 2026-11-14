(* SPDX-License-Identifier: BSD-3-Clause
   Comparison-retiring rounds reuse the ordinary arbitration, numeric slot
   advancement, issue and publication operations. Every stage reads the same
   incoming core. This partial extension is not a new admitted CFG profile:
   other control phases remain explicit Unknown. *)
From Stdlib Require Import List Bool ZArith QArith.
From WcetProof Require Import RegisterIdentity Word32 CacheLRU MachineInstructions MachineRetirement
 AssemblyValueSemantics AssemblyOrderSemantics MachineRoundCore MachineRoundStructure BranchFlagDependencies
 MachineComparisonCommit CollectingTimedRound LocalRoundTiming.
Import ListNotations.
Set Implicit Arguments.

(* One program input supplies both numeric effects and comparison/flag effects. *)
Definition comparison_round_numeric instruction := match instruction with
 | OrderBase (LoopAdd dst src k) =>
   if loop_regular dst && loop_regular src then Some (MachineBinary MachineAdd dst src (MachineConstant k)) else None
 | OrderBase (LoopSub dst src k) =>
   if loop_regular dst && loop_regular src then Some (MachineBinary MachineSub dst src (MachineConstant k)) else None
 | _ => None end.
Definition comparison_round_model program parameters := MachineRoundModel
 (fun pc=>match program pc with
   | Some ins => option_map RetirementNumeric (comparison_round_numeric ins)
   | None => None end)
 (round_core_model_capacity parameters) (round_core_model_theta parameters)
 (round_core_model_rho parameters) (round_core_model_request_size parameters).
Definition comparison_round_is_retiring program slot := match slot with
 | RoundActive task => match round_core_task_phase task with
   | RoundMEM => match program (occurrence_address (round_core_task_occurrence task)) with
     | Some (OrderBase ins) => match order_comparison ins with Some _=>true | None=>false end
     | _ => false end
   | _ => false end
 | _ => false end.
Definition comparison_round_selected program core :=
 machine_round_find_slot (comparison_round_is_retiring program)
 (machine_round_slot_list (round_core_slots core)) 0.
Definition comparison_round_keys instruction := match instruction with
 | OrderBase base => match order_comparison base with
   | Some (r,_) => if loop_regular r then Some (machine_register_keys [r;CPSR]) else None
   | None => option_map machine_dependency_keys (comparison_round_numeric instruction) end
 | OrderBranch _ _ => Some [register_key CPSR] end.
Definition comparison_round_reservations program slot := match slot with
 | RoundActive task => match round_core_task_phase task with
   | RoundEX | RoundMEM => match program (occurrence_address (round_core_task_occurrence task)) with
     | Some ins => comparison_round_keys ins | None => None end
   | _ => Some [] end
 | _ => Some [] end.
Definition comparison_round_clear program core keys :=
 forallb (fun slot=>match comparison_round_reservations program slot with
 | None => false
 | Some occupied => forallb (fun key=>negb (existsb (Nat.eqb key) occupied)) keys end)
 (machine_round_slot_list (round_core_slots core)).
Definition comparison_round_fetch_supported ins := match ins with
 | OrderBranch _ target => Z.leb 0 target
 | OrderBase _ => match comparison_round_keys ins with Some _=>true | None=>false end end.
Definition comparison_round_issue program model core :=
 let occurrence := InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core) in
 (* An absent source instruction issues no access: pending tasks may still advance. *)
 match program (round_core_fetch_pc core) with
 | None => RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
     (round_core_cache core) (round_core_fetch_pc core))
 | Some ins => match occurrence_pc (Some occurrence) with
   | PcUnknown _ => RoundCoreUnknown RoundUnsupportedAddress
   | PcOperand sequential => if comparison_round_fetch_supported ins then
     let hit := cache_hit (round_core_cache core) (round_core_fetch_pc core) in
     let post := cache_concrete_access Z.eq_dec (round_core_model_capacity model)
       (fun address : Z=>address) (round_core_cache core) (round_core_fetch_pc core) in
     RoundCoreSuccess (MachineRoundIssue
       (RoundActive (MachineRoundTask occurrence sequential (if hit then RoundDI else RoundMissFI)
         (machine_round_capture core occurrence) [] post)) (Some occurrence) hit post sequential)
     else RoundCoreUnknown RoundUnsupportedInstruction end end.

Definition comparison_round_comparison_stage program core decode index task keys :=
 match round_core_task_phase task with
 | RoundMissFI => RoundCoreSuccess (MachineRoundSlotOutput
     (RoundActive (machine_round_task_phase_set task RoundDI)) None)
 | RoundDI => RoundCoreSuccess (MachineRoundSlotOutput
     (if machine_round_chosen decode index && comparison_round_clear program core keys
      then RoundActive (machine_round_task_decoded core task) else RoundActive task) None)
 | RoundEX => RoundCoreSuccess (MachineRoundSlotOutput
     (RoundActive (machine_round_task_executed task [])) None)
 | RoundMEM => RoundCoreUnknown RoundSimultaneousRetirement end.
Definition comparison_round_base_stage program model core decode index task ins :=
 match comparison_round_keys (OrderBase ins) with
 | None => RoundCoreUnknown RoundUnsupportedInstruction
 | Some keys => match order_comparison ins with
   | Some _ => comparison_round_comparison_stage program core decode index task keys
   | None => match round_core_task_phase task with
     | RoundDI => RoundCoreSuccess (MachineRoundSlotOutput
       (if machine_round_chosen decode index && comparison_round_clear program core keys
        then RoundActive (machine_round_task_decoded core task) else RoundActive task) None)
     | _ => machine_round_advance_slot model core decode index (RoundActive task) end
   end end.

(* Other stages may advance but cannot publish a second retirement. A dependent
   branch stays DI for this entire round, even though CMP publishes at its end. *)
Definition comparison_round_other_slot program model core decode index slot :=
 let result := match slot with
 | RoundActive task => match program (occurrence_address (round_core_task_occurrence task)) with
   | Some (OrderBranch _ _) => match round_core_task_phase task with
     | RoundDI => if branch_machine_flags_clear program
       (occurrence_number (round_core_task_occurrence task)) (round_core_slots core)
       then RoundCoreUnknown RoundUnsupportedInstruction
       else RoundCoreSuccess (MachineRoundSlotOutput slot None)
     | RoundMissFI => RoundCoreSuccess (MachineRoundSlotOutput
       (RoundActive (machine_round_task_phase_set task RoundDI)) None)
     | _ => RoundCoreUnknown RoundUnsupportedInstruction end
   | Some (OrderBase ins) => comparison_round_base_stage program model core decode index task ins
   | None => RoundCoreUnknown RoundMissingInstruction end
 | _ => machine_round_advance_slot model core decode index slot end in
 match result with
 | RoundCoreUnknown reason => RoundCoreUnknown reason
 | RoundCoreSuccess output => match machine_round_output_retirement output with
   | None => RoundCoreSuccess output
   | Some _ => RoundCoreUnknown RoundSimultaneousRetirement end end.
Definition comparison_round_slot program model core selected retired index slot :=
 if Nat.eqb index selected then
 RoundCoreSuccess (MachineRoundSlotOutput (RoundReusable RoundOldDone) (Some retired))
 else comparison_round_other_slot program model core (machine_round_decode_index (round_core_slots core)) index slot.

Definition comparison_round_assemble program model core selected retired :=
 let slots := round_core_slots core in
 let chosen := machine_round_reuse_index slots in
 let issue_result := match chosen with
 | Some _ => comparison_round_issue program model core
 | None => RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
   (round_core_cache core) (round_core_fetch_pc core)) end in
 match issue_result with
 | RoundCoreUnknown reason => RoundCoreUnknown reason
 | RoundCoreSuccess issue =>
   match comparison_round_slot program model core selected retired 0 (round_core_slot0 slots),
         comparison_round_slot program model core selected retired 1 (round_core_slot1 slots),
         comparison_round_slot program model core selected retired 2 (round_core_slot2 slots) with
   | RoundCoreSuccess first,RoundCoreSuccess second,RoundCoreSuccess third =>
     RoundCoreSuccess (machine_round_publish_preparation model core chosen issue first second third (Some retired))
   | RoundCoreUnknown reason,_,_ | _,RoundCoreUnknown reason,_ | _,_,RoundCoreUnknown reason => RoundCoreUnknown reason
   end end.
Definition comparison_round_prepare program parameters state core :=
 match comparison_round_selected program core with
 | None => RoundCoreUnknown RoundUnsupportedInstruction
 | Some selected => match machine_comparison_commit program state core selected with
   | None => RoundCoreUnknown RoundInvalidTask
   | Some (published,committed,event) =>
     let retired := MachineRoundRetirement (round_core_registers committed) event in
     match comparison_round_assemble program (comparison_round_model program parameters) core selected retired with
     | RoundCoreUnknown reason => RoundCoreUnknown reason
     | RoundCoreSuccess prepared => RoundCoreSuccess (published,prepared)
     end end end.

Theorem comparison_round_architectural_publication program parameters state core published prepared :
 comparison_round_prepare program parameters state core = RoundCoreSuccess (published,prepared) ->
 order_step program state published /\
 loop_registers (order_core published) = loop_registers (order_core state).
Proof.
 unfold comparison_round_prepare.
 destruct (comparison_round_selected program core) as [selected|]; try discriminate.
 destruct (machine_comparison_commit program state core selected) as [[[next committed] event]|] eqn:Hcommit; try discriminate.
 destruct (comparison_round_assemble program (comparison_round_model program parameters) core selected
 (MachineRoundRetirement (round_core_registers committed) event)); try discriminate.
 intro H; inversion H; subst.
 destruct (machine_comparison_commit_sound program state core selected Hcommit) as [Hs [Hr _]]. auto.
Qed.

Theorem comparison_round_branch_waits program model core decode index task condition target :
 program (occurrence_address (round_core_task_occurrence task)) = Some (OrderBranch condition target) ->
 round_core_task_phase task = RoundDI ->
 branch_machine_flags_clear program (occurrence_number (round_core_task_occurrence task)) (round_core_slots core) = false ->
 comparison_round_other_slot program model core decode index (RoundActive task) =
 RoundCoreSuccess (MachineRoundSlotOutput (RoundActive task) None).
Proof. intros Hlookup Hphase Hclear. unfold comparison_round_other_slot.
 now rewrite Hlookup,Hphase,Hclear. Qed.

Inductive comparison_round_timed_step program parameters delay :
 (order_state * machine_round_core * Q) -> local_round_label ->
 (order_state * machine_round_core * Q) -> Prop :=
| ComparisonRoundTimed state core clock published prepared finish :
 comparison_round_prepare program parameters state core = RoundCoreSuccess (published,prepared) ->
 local_round_step delay clock (machine_local_prepared_label prepared) finish ->
 comparison_round_timed_step program parameters delay (state,core,clock)
 (machine_local_prepared_label prepared) (published,machine_round_prepared_after prepared,finish).
Theorem comparison_round_charge program parameters delay before label after :
 comparison_round_timed_step program parameters delay before label after ->
 (snd after-snd before <= local_round_charge delay label)%Q.
Proof. intro H; inversion H; subst. simpl. eapply local_round_charge_sound; eauto. Qed.

Theorem comparison_round_pending_comparison_stalls_branch program model core decode index branch older base r k condition target :
 program (occurrence_address (round_core_task_occurrence branch)) = Some (OrderBranch condition target) ->
 round_core_task_phase branch = RoundDI ->
 In (RoundActive older) (machine_round_slot_list (round_core_slots core)) ->
 (occurrence_number (round_core_task_occurrence older) < occurrence_number (round_core_task_occurrence branch))%nat ->
 program (occurrence_address (round_core_task_occurrence older)) = Some (OrderBase base) ->
 order_comparison base = Some (r,k) ->
 comparison_round_other_slot program model core decode index (RoundActive branch) =
 RoundCoreSuccess (MachineRoundSlotOutput (RoundActive branch) None).
Proof.
 intros Hbranch Hphase Hin Holder Hlookup Hcompare.
 eapply comparison_round_branch_waits; eauto.
 eapply branch_machine_pending_writer_blocks; eauto.
 unfold order_writes_flags. now rewrite Hcompare.
Qed.

Theorem comparison_round_assemble_frame program model core selected retired prepared :
 comparison_round_assemble program model core selected retired = RoundCoreSuccess prepared ->
 machine_round_prepared_before prepared = core /\
 round_core_registers (machine_round_prepared_after prepared) = machine_round_retired_registers retired /\
 round_core_service (machine_round_prepared_after prepared) = round_core_service core.
Proof.
 unfold comparison_round_assemble.
 destruct (match machine_round_reuse_index (round_core_slots core) with
 | Some _ => comparison_round_issue program model core
 | None => RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
 (round_core_cache core) (round_core_fetch_pc core)) end) as [issue|reason]; try discriminate.
 destruct (comparison_round_slot program model core selected retired 0 (round_core_slot0 (round_core_slots core))) as [first|reason]; try discriminate;
 destruct (comparison_round_slot program model core selected retired 1 (round_core_slot1 (round_core_slots core))) as [second|reason]; try discriminate;
 destruct (comparison_round_slot program model core selected retired 2 (round_core_slot2 (round_core_slots core))) as [third|reason]; try discriminate.
 intro H; inversion H; subst. repeat split; reflexivity.
Qed.

Theorem comparison_round_commits_current_registers program parameters state core published prepared :
 comparison_round_prepare program parameters state core = RoundCoreSuccess (published,prepared) ->
 round_core_registers (machine_round_prepared_after prepared) =
 register_write (round_core_registers core) R15 (word_wrap (order_pc published)) /\
 round_core_service (machine_round_prepared_after prepared) = round_core_service core.
Proof.
 unfold comparison_round_prepare.
 destruct (comparison_round_selected program core) as [selected|]; try discriminate.
 destruct (machine_comparison_commit program state core selected) as [[[next committed] event]|] eqn:Hcommit; try discriminate.
 destruct (comparison_round_assemble program (comparison_round_model program parameters) core selected
 (MachineRoundRetirement (round_core_registers committed) event)) as [result|reason] eqn:Hassemble; try discriminate.
 intro H; inversion H; subst.
 destruct (@comparison_round_assemble_frame program (comparison_round_model program parameters) core selected (MachineRoundRetirement (round_core_registers committed) event) prepared Hassemble) as [_ [Hr Hservice]]. simpl in Hr.
 destruct (machine_comparison_commit_sound program state core selected Hcommit) as [_ [_ [Hregisters _]]].
 rewrite Hr,Hregisters. auto.
Qed.

Theorem comparison_round_assemble_execution program model core selected retired prepared :
 comparison_round_assemble program model core selected retired = RoundCoreSuccess prepared ->
 exists issue first second third,
 comparison_round_slot program model core selected retired 0 (round_core_slot0 (round_core_slots core)) = RoundCoreSuccess first /\
 comparison_round_slot program model core selected retired 1 (round_core_slot1 (round_core_slots core)) = RoundCoreSuccess second /\
 comparison_round_slot program model core selected retired 2 (round_core_slot2 (round_core_slots core)) = RoundCoreSuccess third /\
 prepared = machine_round_publish_preparation model core (machine_round_reuse_index (round_core_slots core)) issue first second third (Some retired).
Proof.
 unfold comparison_round_assemble.
 destruct (match machine_round_reuse_index (round_core_slots core) with
 | Some _ => comparison_round_issue program model core
 | None => RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
 (round_core_cache core) (round_core_fetch_pc core)) end) as [issue|reason]; try discriminate.
 destruct (comparison_round_slot program model core selected retired 0 (round_core_slot0 (round_core_slots core))) as [first|reason] eqn:H0; try discriminate;
 destruct (comparison_round_slot program model core selected retired 1 (round_core_slot1 (round_core_slots core))) as [second|reason] eqn:H1; try discriminate;
 destruct (comparison_round_slot program model core selected retired 2 (round_core_slot2 (round_core_slots core))) as [third|reason] eqn:H2; try discriminate.
 intro H; inversion H; subst. exists issue,first,second,third. auto.
Qed.

(* Reuse the established arbitration theorem: issuing a fresh instruction
   cannot overwrite any incoming live slot, including a stalled branch. *)
Theorem comparison_round_active_update_visible program model core selected retired prepared index task output :
 comparison_round_assemble program model core selected retired = RoundCoreSuccess prepared ->
 nth_error (machine_round_slot_list (round_core_slots core)) index = Some (RoundActive task) ->
 comparison_round_slot program model core selected retired index (RoundActive task) = RoundCoreSuccess output ->
 nth_error (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) index =
 Some (machine_round_output_slot output).
Proof.
 intros Hprepare Hslot Hadvance.
 pose proof (machine_round_reuse_never_selects_active _ _ _ Hslot) as Hreuse.
 destruct (@comparison_round_assemble_execution program model core selected retired prepared Hprepare)
 as [issue [first [second [third [H0 [H1 [H2 Hprepared]]]]]]]. rewrite Hprepared.
 destruct index as [|[|[|index]]]; cbn [machine_round_slot_list nth_error] in Hslot;
 try discriminate; [| | |destruct index; discriminate].
 - injection Hslot as Hslot. rewrite Hslot,Hadvance in H0. inversion H0; subst.
   cbn [machine_round_publish_preparation machine_round_prepared_after round_core_slots
   machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2 nth_error]. now rewrite Hreuse.
 - injection Hslot as Hslot. rewrite Hslot,Hadvance in H1. inversion H1; subst.
   cbn [machine_round_publish_preparation machine_round_prepared_after round_core_slots
   machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2 nth_error]. now rewrite Hreuse.
 - injection Hslot as Hslot. rewrite Hslot,Hadvance in H2. inversion H2; subst.
   cbn [machine_round_publish_preparation machine_round_prepared_after round_core_slots
   machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2 nth_error]. now rewrite Hreuse.
Qed.

(* Rounds before comparison retirement publish fetch and slot changes only.
   The same three-slot arbitration and combined publication are reused. Numeric
   retirement and remaining control phases are still unsupported in this route. *)
Definition comparison_round_prepublication program model core :=
 let slots := round_core_slots core in
 let decode := machine_round_decode_index slots in
 let chosen := machine_round_reuse_index slots in
 let issue_result := match chosen with
 | Some _ => comparison_round_issue program model core
 | None => RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
   (round_core_cache core) (round_core_fetch_pc core)) end in
 match issue_result with
 | RoundCoreUnknown reason => RoundCoreUnknown reason
 | RoundCoreSuccess issue =>
   match comparison_round_other_slot program model core decode 0 (round_core_slot0 slots),
         comparison_round_other_slot program model core decode 1 (round_core_slot1 slots),
         comparison_round_other_slot program model core decode 2 (round_core_slot2 slots) with
   | RoundCoreSuccess first,RoundCoreSuccess second,RoundCoreSuccess third =>
     RoundCoreSuccess (machine_round_publish_preparation model core chosen issue first second third None)
   | RoundCoreUnknown reason,_,_ | _,RoundCoreUnknown reason,_ | _,_,RoundCoreUnknown reason => RoundCoreUnknown reason
   end end.
Definition comparison_pipeline_prepare program parameters state core :=
 match comparison_round_selected program core with
 | Some _ => comparison_round_prepare program parameters state core
 | None => match comparison_round_prepublication program (comparison_round_model program parameters) core with
   | RoundCoreSuccess prepared => RoundCoreSuccess (state,prepared)
   | RoundCoreUnknown reason => RoundCoreUnknown reason end end.

Theorem comparison_prepublication_register_frame program model core prepared :
 comparison_round_prepublication program model core = RoundCoreSuccess prepared ->
 round_core_registers (machine_round_prepared_after prepared) = round_core_registers core.
Proof.
 unfold comparison_round_prepublication.
 destruct (match machine_round_reuse_index (round_core_slots core) with
 | Some _ => comparison_round_issue program model core
 | None => RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
 (round_core_cache core) (round_core_fetch_pc core)) end); try discriminate.
 destruct (comparison_round_other_slot program model core (machine_round_decode_index (round_core_slots core)) 0 (round_core_slot0 (round_core_slots core))); try discriminate;
 destruct (comparison_round_other_slot program model core (machine_round_decode_index (round_core_slots core)) 1 (round_core_slot1 (round_core_slots core))); try discriminate;
 destruct (comparison_round_other_slot program model core (machine_round_decode_index (round_core_slots core)) 2 (round_core_slot2 (round_core_slots core))); try discriminate.
 intro H; inversion H; reflexivity.
Qed.

Theorem comparison_pipeline_architectural_coverage program parameters state core published prepared :
 comparison_pipeline_prepare program parameters state core = RoundCoreSuccess (published,prepared) ->
 published = state \/ order_step program state published.
Proof.
 unfold comparison_pipeline_prepare.
 destruct (comparison_round_selected program core).
 - intro H. right. exact (proj1 (comparison_round_architectural_publication program parameters state core H)).
 - destruct (comparison_round_prepublication program (comparison_round_model program parameters) core); try discriminate.
   intro H; inversion H; auto.
Qed.

Theorem comparison_stage_progress program core decode index task keys :
 round_core_task_phase task <> RoundMEM ->
 exists output, comparison_round_comparison_stage program core decode index task keys = RoundCoreSuccess output.
Proof.
 intro H. unfold comparison_round_comparison_stage.
 destruct (round_core_task_phase task); try contradiction; eauto.
Qed.
Theorem comparison_stage_operand_preservation program core decode index task keys :
 round_core_task_phase task = RoundEX ->
 comparison_round_comparison_stage program core decode index task keys =
 RoundCoreSuccess (MachineRoundSlotOutput
 (RoundActive (MachineRoundTask (round_core_task_occurrence task) (round_core_task_sequential_pc task)
 RoundMEM (round_core_task_operands task) [] (round_core_task_cache task))) None).
Proof. intro H. unfold comparison_round_comparison_stage. now rewrite H. Qed.

(* Successful shared-key checking excludes every reserved key in every live
   decoded instruction. Aliases are already mapped to canonical register keys. *)
Theorem comparison_round_clear_excludes program core keys slot occupied key :
 comparison_round_clear program core keys = true ->
 In slot (machine_round_slot_list (round_core_slots core)) ->
 comparison_round_reservations program slot = Some occupied ->
 In key keys -> ~ In key occupied.
Proof.
 intros Hclear Hslot Hoccupied Hkey Hin.
 unfold comparison_round_clear in Hclear.
 apply forallb_forall with (x:=slot) in Hclear; auto. rewrite Hoccupied in Hclear.
 apply forallb_forall with (x:=key) in Hclear; auto.
 apply negb_true_iff in Hclear.
 assert (E : existsb (Nat.eqb key) occupied = true).
 { apply existsb_exists. exists key. split; auto. apply Nat.eqb_refl. }
 congruence.
Qed.

Inductive comparison_pipeline_timed_step program parameters delay :
 (order_state * machine_round_core * Q) -> local_round_label ->
 (order_state * machine_round_core * Q) -> Prop :=
| ComparisonPipelineTimed state core clock published prepared finish :
 comparison_pipeline_prepare program parameters state core = RoundCoreSuccess (published,prepared) ->
 local_round_step delay clock (machine_local_prepared_label prepared) finish ->
 comparison_pipeline_timed_step program parameters delay (state,core,clock)
 (machine_local_prepared_label prepared) (published,machine_round_prepared_after prepared,finish).
Theorem comparison_pipeline_round_charge program parameters delay before label after :
 comparison_pipeline_timed_step program parameters delay before label after ->
 (snd after-snd before <= local_round_charge delay label)%Q.
Proof. intro H; inversion H; subst. simpl. eapply local_round_charge_sound; eauto. Qed.
