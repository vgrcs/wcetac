(* SPDX-License-Identifier: BSD-3-Clause
   Executable collecting counterpart of CfgRound for the countdown milestone.
   Existing interval/guard, cache and pipeline domains are reused. Whole-round
   concrete containment and progress are still obligations; this module does
   not authorize a verified acceptance verdict. No traversal evidence is read. *)
From Stdlib Require Import List Bool ZArith QArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions CacheLRU LRSemantics
 AssemblyValueSemantics AssemblyValues AssemblyOrderSemantics AssemblyOrderValues
 MachineRoundCore CollectingSlots CollectingCache CollectingRound ComparisonRound
 CollectingComparisonStages CollectingBranchBoundary BranchDecodeValues BranchFlagDependencies
 MachineComparisonCommit CfgRound.
Import ListNotations.
Set Implicit Arguments.

(* Representative values are used ONLY for structural queries. No instruction
   effect or branch condition is evaluated on this shape representative. *)
Definition acfg_shape core := MachineRoundCore (fun _=>0%Z) (collecting_fetch_pc core)
 (collecting_slots_shape (collecting_core_slots core)) (collecting_next_issue core)
 (collecting_next_request core) (collecting_cache core) (lr_service_initial 0%Q).
Definition acfg_location a := OrderState (LoopState (branch_value_pc a) (fun _=>0%Z) (value_zero (order_value_core a))) false false.
Definition acfg_issue program model core :=
 let occurrence:=InstructionOccurrence (collecting_next_issue core) (collecting_fetch_pc core) in
 match program (collecting_fetch_pc core) with
 | None=>RoundCoreSuccess [collecting_idle_issue core]
 | Some ins=>match occurrence_pc (Some occurrence) with
   | PcUnknown _=>RoundCoreUnknown RoundUnsupportedAddress
   | PcOperand sequential=>if comparison_round_fetch_supported ins then
     let post:=cache_must_access Z.eq_dec (round_core_model_capacity model) (fun pc:Z=>pc)
       (collecting_cache core) (collecting_fetch_pc core) in
     RoundCoreSuccess (map (fun hit:bool=>CollectingIssue
       (CollectingActive (CollectingTask occurrence sequential (if hit then RoundDI else RoundMissFI)
       (collecting_capture core occurrence) [] post)) (Some occurrence) hit post sequential)
       (collecting_cache_outcomes (collecting_cache core) (collecting_fetch_pc core)))
     else RoundCoreUnknown RoundUnsupportedInstruction end end.
Definition acfg_pc_supported pc := (0 <=? pc)%Z && (pc <=? word_maximum)%Z.
Definition acfg_branch_stage program a core decode index task :=
 match collecting_task_phase task with
 | RoundMissFI=>RoundCoreSuccess [CollectingSlotOutput (CollectingActive (collecting_task_phase_set task RoundDI)) None]
 | RoundDI=>if machine_round_chosen decode index && branch_machine_flags_clear program
   (occurrence_number (collecting_task_occurrence task)) (collecting_slots_shape (collecting_core_slots core)) then
   match branch_value_targets program (collecting_task_occurrence task) a with
   | None=>RoundCoreUnknown RoundUnsupportedInstruction
   | Some targets=>if forallb (fun b=>acfg_pc_supported (branch_value_pc b)) targets then
     RoundCoreSuccess (map (fun b=>CollectingSlotOutput
       (CollectingActive (CollectingTask (collecting_task_occurrence task) (collecting_task_sequential_pc task)
       RoundEX (collecting_capture core (collecting_task_occurrence task))
       [(R15,SignedInterval (branch_value_pc b) (branch_value_pc b))] (collecting_task_cache task))) None) targets)
     else RoundCoreUnknown RoundUnsupportedAddress end
   else RoundCoreSuccess [CollectingSlotOutput (CollectingActive task) None]
 | RoundEX=>RoundCoreSuccess [CollectingSlotOutput (CollectingActive (collecting_task_phase_set task RoundMEM)) None]
 | RoundMEM=>RoundCoreUnknown RoundSimultaneousRetirement end.
Definition acfg_single {A} (result:machine_round_result A) := match result with
 | RoundCoreSuccess output=>RoundCoreSuccess [output]
 | RoundCoreUnknown reason=>RoundCoreUnknown reason end.
Definition acfg_other_slot program model a core index slot :=
 let decode:=collecting_decode_index (collecting_core_slots core) in
 match slot with
 | CollectingReusable _=>RoundCoreSuccess [CollectingSlotOutput slot None]
 | CollectingActive task=>match program (occurrence_address (collecting_task_occurrence task)) with
   | Some (OrderBranch _ _)=>acfg_branch_stage program a core decode index task
   | Some (OrderBase ins)=>match comparison_round_keys (OrderBase ins) with
     | None=>RoundCoreUnknown RoundUnsupportedInstruction
     | Some keys=>match order_comparison ins with
       | Some _=>acfg_single (collecting_comparison_stage program core decode index task keys)
       | None=>match collecting_task_phase task with
         | RoundDI=>RoundCoreSuccess [CollectingSlotOutput
           (if machine_round_chosen decode index && collecting_comparison_clear program core keys
            then CollectingActive (collecting_task_decoded core task) else slot) None]
         | RoundMEM=>RoundCoreUnknown RoundSimultaneousRetirement
         | _=>acfg_single (collecting_advance_slot model core decode index slot) end end end
   | None=>RoundCoreUnknown RoundMissingInstruction end end.
Definition acfg_slot program model a core retiring retired index slot :=
 if machine_round_chosen retiring index then
 RoundCoreSuccess [CollectingSlotOutput (CollectingReusable RoundOldDone) retired]
 else acfg_other_slot program model a core index slot.
Definition acfg_flush keep slots := CollectingSlots
 (if machine_round_chosen keep 0 then collecting_slot0 slots else CollectingReusable RoundReady)
 (if machine_round_chosen keep 1 then collecting_slot1 slots else CollectingReusable RoundReady)
 (if machine_round_chosen keep 2 then collecting_slot2 slots else CollectingReusable RoundReady).
Definition acfg_control_finish selected retiring next prepared := match selected with
 | None=>prepared
 | Some _=>let c:=collecting_prepared_after prepared in
   CollectingPrepared (CollectingCore (collecting_registers c)
   (if match retiring with Some i=>machine_round_chosen selected i | None=>false end
    then branch_value_pc next else collecting_fetch_pc c)
   (acfg_flush selected (collecting_core_slots c)) (collecting_next_issue c)
   (collecting_next_request c) (collecting_cache c))
   (collecting_prepared_miss prepared) (collecting_prepared_events prepared) end.
Definition acfg_assemble program model a core next retiring retired selected :=
 let chosen:=collecting_reuse_index (collecting_core_slots core) in
 let issues:=match selected,chosen with
 | None,Some _=>acfg_issue program model core
 | _,_=>RoundCoreSuccess [collecting_idle_issue core] end in
 match issues,
 acfg_slot program model a core retiring retired 0 (collecting_slot0 (collecting_core_slots core)),
 acfg_slot program model a core retiring retired 1 (collecting_slot1 (collecting_core_slots core)),
 acfg_slot program model a core retiring retired 2 (collecting_slot2 (collecting_core_slots core)) with
 | RoundCoreSuccess fresh,RoundCoreSuccess first,RoundCoreSuccess second,RoundCoreSuccess third=>
   RoundCoreSuccess (flat_map (fun issue=>flat_map (fun x=>flat_map (fun y=>map (fun z=>
   (next,acfg_control_finish selected retiring next
    (collecting_publish_preparation core chosen issue x y z retired))) third) second) first) fresh)
 | RoundCoreUnknown reason,_,_,_ | _,RoundCoreUnknown reason,_,_
 | _,_,RoundCoreUnknown reason,_ | _,_,_,RoundCoreUnknown reason=>RoundCoreUnknown reason end.

(* Architectural/core GP coherence is required by the concrete interpretation.
   On retirement the checked architecture gives the same committed GP values;
   retain buffered numeric effects on private keys, and publish the separate
   wrapped PC. Comparison and branch publication preserve private keys. *)
Definition acfg_retirement_base program a core task :=
 match program (branch_value_pc a) with
 | Some (OrderBase ins)=>match order_comparison ins with
   | None=>machine_commit (collecting_registers core) (collecting_task_results task)
   | Some _=>collecting_registers core end
 | _=>collecting_registers core end.
Definition acfg_commit_registers base next := register_write
 (fun key=>if (key <? 15)%nat then value_registers (order_value_core next) key else base key)
 R15 (machine_singleton (branch_value_pc next)).
Definition acfg_retirements program a core index :=
 match nth_error (collecting_slot_list (collecting_core_slots core)) index with
 | Some (CollectingActive task)=>
   match collecting_slot_shape (CollectingActive task) with
   | RoundActive shaped=>
     if machine_round_phase_eqb (collecting_task_phase task) RoundMEM &&
        comparison_retirement_oldest shaped (collecting_slots_shape (collecting_core_slots core)) &&
        Z.eqb (branch_value_pc a) (occurrence_address (collecting_task_occurrence task)) then
       match order_successors program a with
       | Some nexts=>RoundCoreSuccess (map (fun next=>(next,
         CollectingRetirement (acfg_commit_registers (acfg_retirement_base program a core task) next)
         (RoundRetireObservation (collecting_task_occurrence task) (branch_value_pc next)
          (collecting_task_cache task)))) nexts)
       | None=>RoundCoreUnknown RoundUnsupportedInstruction end
     else RoundCoreUnknown RoundInvalidTask
   | _=>RoundCoreUnknown RoundInvalidTask end
 | _=>RoundCoreUnknown RoundInvalidTask end.

(* Failure of any represented alternative is propagated, never discarded. *)
Fixpoint acfg_concat {A B} (f:A -> machine_round_result (list B)) xs :=
 match xs with
 | []=>RoundCoreSuccess []
 | x::rest=>match f x,acfg_concat f rest with
   | RoundCoreSuccess ys,RoundCoreSuccess zs=>RoundCoreSuccess (ys++zs)
   | RoundCoreUnknown reason,_ | _,RoundCoreUnknown reason=>RoundCoreUnknown reason end end.
Definition acfg_prepare program parameters a core :=
 let model:=comparison_round_model program parameters in
 let shaped:=acfg_shape core in
 let selected:=cfg_selected_control program (acfg_location a) shaped in
 let safe:=match selected with
 | None=>true
 | Some index=>match nth_error (machine_round_slot_list (round_core_slots shaped)) index with
   | Some (RoundActive task)=>comparison_retirement_oldest task (round_core_slots shaped)
   | _=>false end end in
 if safe then
 let retiring:=machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots shaped)) 0 in
 match retiring with
 | None=>acfg_assemble program model a core a None None selected
 | Some index=>match acfg_retirements program a core index with
   | RoundCoreUnknown reason=>RoundCoreUnknown reason
   | RoundCoreSuccess nexts=>acfg_concat (fun item=>
       acfg_assemble program model a core (fst item) retiring (Some (snd item)) selected) nexts end end
 else RoundCoreUnknown RoundInvalidTask.
