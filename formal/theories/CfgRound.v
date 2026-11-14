(* SPDX-License-Identifier: BSD-3-Clause
   Integrated executable round for the countdown milestone. Reuses the existing
   three slots, issue arbitration, resource checks and simultaneous publication.
   This is not yet an admitted consumer profile: preservation and collecting
   fixed-point validation remain required. Failed checks are Unknown, never an
   empty successor set. No count or loop-bound input is used. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineRetirement
 AssemblyValueSemantics AssemblyOrderSemantics MachineRoundCore ComparisonRound
 MachineComparisonCommit BranchFlagDependencies BranchControlEffects CollectingBranchBoundary.
Import ListNotations.
Set Implicit Arguments.

Definition cfg_is_branch program task :=
 branch_supported program (occurrence_address (round_core_task_occurrence task)).
Definition cfg_mem slot := match slot with
 | RoundActive task=>machine_round_phase_eqb (round_core_task_phase task) RoundMEM
 | _=>false end.
Definition cfg_registers_agree first second :=
 forallb (fun key=>Z.eqb (first key) (second key)) (seq 0 15).
Definition cfg_retired_pc_agrees retired next := match machine_round_retired_event retired with
 | RoundRetireObservation _ pc _=>Z.eqb pc (order_pc next)
 | _=>false end.
Definition cfg_retirement program model state core index :=
 match nth_error (machine_round_slot_list (round_core_slots core)) index with
 | Some (RoundActive task)=>
   if machine_round_phase_eqb (round_core_task_phase task) RoundMEM &&
      comparison_retirement_oldest task (round_core_slots core) &&
      Z.eqb (order_pc state) (occurrence_address (round_core_task_occurrence task)) then
   match program (order_pc state) with
   | Some (OrderBase ins)=>match order_comparison ins with
     | Some _=>match machine_comparison_commit program state core index with
       | Some (next,after,event)=>Some (next,MachineRoundRetirement (round_core_registers after) event)
       | None=>None end
     | None=>match order_next program state,
       machine_round_advance_slot model core None index (RoundActive task) with
       | Some next,RoundCoreSuccess output=>match machine_round_output_retirement output with
         | Some retired=>if cfg_registers_agree (loop_registers (order_core next)) (machine_round_retired_registers retired) && cfg_retired_pc_agrees retired next
           then Some (next,retired) else None
         | None=>None end
       | _,_=>None end end
   | Some (OrderBranch _ _)=>match order_next program state,round_core_task_results task with
     | Some next,[(R15,target)]=>if Z.eqb target (order_pc next) then
       Some (next,MachineRoundRetirement
       (register_write (round_core_registers core) R15 (word_wrap target))
       (RoundRetireObservation (round_core_task_occurrence task) target (round_core_task_cache task)))
       else None
     | _,_=>None end
   | None=>None end else None
 | _=>None end.

(* The saved target is the decoded control decision. EX advances that buffered
   decision; it neither rereads newer flags nor redirects fetch. Publication is
   still at retirement. This representation uses the existing task result buffer. *)
Definition cfg_branch_stage program state core decode index task :=
 match round_core_task_phase task with
 | RoundMissFI=>RoundCoreSuccess (MachineRoundSlotOutput
   (RoundActive (machine_round_task_phase_set task RoundDI)) None)
 | RoundDI=>if machine_round_chosen decode index && branch_machine_flags_clear program
   (occurrence_number (round_core_task_occurrence task)) (round_core_slots core) then
   match branch_decode_effect program (round_core_task_occurrence task) state with
   | Some (_,next)=>RoundCoreSuccess (MachineRoundSlotOutput
     (RoundActive (MachineRoundTask (round_core_task_occurrence task) (round_core_task_sequential_pc task)
     RoundEX (machine_round_capture core (round_core_task_occurrence task))
     [(R15,order_pc next)] (round_core_task_cache task))) None)
   | None=>RoundCoreUnknown RoundUnsupportedInstruction end
   else RoundCoreSuccess (MachineRoundSlotOutput (RoundActive task) None)
 | RoundEX=>RoundCoreSuccess (MachineRoundSlotOutput
   (RoundActive (machine_round_task_phase_set task RoundMEM)) None)
 | RoundMEM=>RoundCoreUnknown RoundSimultaneousRetirement end.
Definition cfg_slot program model state core retiring retired index slot :=
 if machine_round_chosen retiring index then
 RoundCoreSuccess (MachineRoundSlotOutput (RoundReusable RoundOldDone) retired)
 else match slot with
 | RoundActive task=>if cfg_is_branch program task then
     cfg_branch_stage program state core (machine_round_decode_index (round_core_slots core)) index task
   else comparison_round_other_slot program model core (machine_round_decode_index (round_core_slots core)) index slot
 | _=>RoundCoreSuccess (MachineRoundSlotOutput slot None) end.
Definition cfg_selected_control program state core :=
 machine_round_find_slot (fun slot=>match slot with
 | RoundActive task=>cfg_is_branch program task &&
   Z.eqb (occurrence_address (round_core_task_occurrence task)) (order_pc state)
 | _=>false end) (machine_round_slot_list (round_core_slots core)) 0.
Definition cfg_flush_slots keep slots := MachineRoundSlots
 (if machine_round_chosen keep 0 then round_core_slot0 slots else RoundReusable RoundReady)
 (if machine_round_chosen keep 1 then round_core_slot1 slots else RoundReusable RoundReady)
 (if machine_round_chosen keep 2 then round_core_slot2 slots else RoundReusable RoundReady).
Definition cfg_control_finish selected retiring next prepared :=
 match selected with
 | None=>prepared
 | Some _=>let c:=machine_round_prepared_after prepared in
   MachineRoundPrepared (machine_round_prepared_before prepared)
   (MachineRoundCore (round_core_registers c)
    (if match retiring with Some i=>machine_round_chosen selected i | None=>false end
     then order_pc next else round_core_fetch_pc c)
    (cfg_flush_slots selected (round_core_slots c)) (round_core_next_issue c)
    (round_core_next_request c) (round_core_cache c) (round_core_service c))
   (machine_round_prepared_request prepared) (machine_round_prepared_events prepared) end.
Definition cfg_assemble program model state core next retiring retired selected :=
 let chosen:=machine_round_reuse_index (round_core_slots core) in
 let issue:=match selected,chosen with
 | None,Some _=>comparison_round_issue program model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end in
 match issue with
 | RoundCoreUnknown reason=>RoundCoreUnknown reason
 | RoundCoreSuccess fresh=>match
 cfg_slot program model state core retiring retired 0 (round_core_slot0 (round_core_slots core)),
 cfg_slot program model state core retiring retired 1 (round_core_slot1 (round_core_slots core)),
 cfg_slot program model state core retiring retired 2 (round_core_slot2 (round_core_slots core)) with
 | RoundCoreSuccess a,RoundCoreSuccess b,RoundCoreSuccess c=>
   RoundCoreSuccess (next,cfg_control_finish selected retiring next
   (machine_round_publish_preparation model core chosen fresh a b c retired))
 | RoundCoreUnknown reason,_,_ | _,RoundCoreUnknown reason,_ | _,_,RoundCoreUnknown reason=>RoundCoreUnknown reason end end.
Definition cfg_prepare program parameters state core :=
 let model:=comparison_round_model program parameters in
 let selected:=cfg_selected_control program state core in
 let selected_safe:=match selected with
 | None=>true
 | Some index=>match nth_error (machine_round_slot_list (round_core_slots core)) index with
   | Some (RoundActive task)=>comparison_retirement_oldest task (round_core_slots core)
   | _=>false end end in
 if selected_safe then
 let retiring:=machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0 in
 match retiring with
 | None=>cfg_assemble program model state core state None None selected
 | Some index=>match cfg_retirement program model state core index with
   | Some (next,retired)=>cfg_assemble program model state core next retiring (Some retired) selected
   | None=>RoundCoreUnknown RoundInvalidTask end end
 else RoundCoreUnknown RoundInvalidTask.

Theorem cfg_registers_agree_sound first second : cfg_registers_agree first second = true ->
 forall key, (key < 15)%nat -> first key = second key.
Proof.
 intros H key Hkey. unfold cfg_registers_agree in H.
 apply forallb_forall with (x:=key) in H.
 - now apply Z.eqb_eq in H.
 - apply in_seq. split; [apply Nat.le_0_l|exact Hkey].
Qed.
Theorem cfg_retirement_architectural program model state core index next retired :
 cfg_retirement program model state core index = Some (next,retired) -> order_step program state next.
Proof.
 unfold cfg_retirement.
 destruct (nth_error (machine_round_slot_list (round_core_slots core)) index) as [[reuse|task]|]; try discriminate.
 destruct (machine_round_phase_eqb (round_core_task_phase task) RoundMEM &&
 comparison_retirement_oldest task (round_core_slots core) &&
 Z.eqb (order_pc state) (occurrence_address (round_core_task_occurrence task))); try discriminate.
 destruct (program (order_pc state)) as [[ins|condition target]|]; try discriminate.
 - destruct (order_comparison ins) as [[r k]|].
   + destruct (machine_comparison_commit program state core index) as [[[published after] event]|] eqn:Hcommit; try discriminate.
     intro H; inversion H; subst. exact (proj1 (machine_comparison_commit_sound program state core index Hcommit)).
   + destruct (order_next program state) as [published|] eqn:Hnext; try discriminate.
     destruct (machine_round_advance_slot model core None index (RoundActive task)) as [output|reason]; try discriminate.
     destruct (machine_round_output_retirement output) as [retirement|]; try discriminate.
     destruct (cfg_registers_agree (loop_registers (order_core published)) (machine_round_retired_registers retirement) && cfg_retired_pc_agrees retirement published); try discriminate.
     intro H; inversion H; subst. exact Hnext.
 - destruct (order_next program state) as [published|] eqn:Hnext; try discriminate.
   destruct (round_core_task_results task) as [|[r target'] rest]; try discriminate.
   destruct r; try discriminate. destruct rest; try discriminate.
   destruct (Z.eqb target' (order_pc published)); try discriminate.
   intro H; inversion H; subst. exact Hnext.
Qed.
Theorem cfg_assemble_architecture program model state core next retiring retired selected published prepared :
 cfg_assemble program model state core next retiring retired selected = RoundCoreSuccess (published,prepared) -> published = next.
Proof.
 unfold cfg_assemble.
 destruct (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>comparison_round_issue program model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end); try discriminate.
 destruct (cfg_slot program model state core retiring retired 0 (round_core_slot0 (round_core_slots core))); try discriminate;
 destruct (cfg_slot program model state core retiring retired 1 (round_core_slot1 (round_core_slots core))); try discriminate;
 destruct (cfg_slot program model state core retiring retired 2 (round_core_slot2 (round_core_slots core))); try discriminate;
 intro H; inversion H; reflexivity.
Qed.
Theorem cfg_prepare_architectural program parameters state core published prepared :
 cfg_prepare program parameters state core = RoundCoreSuccess (published,prepared) ->
 published = state \/ order_step program state published.
Proof.
 unfold cfg_prepare.
 destruct (match cfg_selected_control program state core with
 | None=>true
 | Some index=>match nth_error (machine_round_slot_list (round_core_slots core)) index with
   | Some (RoundActive task)=>comparison_retirement_oldest task (round_core_slots core)
   | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[next retired]|] eqn:Hretire; try discriminate.
   intro H. right.
   pose proof (@cfg_assemble_architecture program (comparison_round_model program parameters) state core next
     (Some index) (Some retired) (cfg_selected_control program state core) published prepared H) as E. subst published.
   eapply cfg_retirement_architectural; eauto.
 - intro H. left. eapply cfg_assemble_architecture; eauto.
Qed.
Theorem cfg_control_finish_keeps_observations selected retiring next prepared :
 machine_round_prepared_events (cfg_control_finish selected retiring next prepared) = machine_round_prepared_events prepared /\
 machine_round_prepared_request (cfg_control_finish selected retiring next prepared) = machine_round_prepared_request prepared /\
 round_core_cache (machine_round_prepared_after (cfg_control_finish selected retiring next prepared)) =
 round_core_cache (machine_round_prepared_after prepared).
Proof. destruct selected; repeat split; reflexivity. Qed.
