(* SPDX-License-Identifier: BSD-3-Clause
   Collecting memory CFG rounds over the existing value/cache/pipeline domains.
   Containment is proved in MemoryPipelineCollectingSound. Complete progress
   and timing-certificate composition remain separate obligations.
   No traversal evidence is read. *)
From Stdlib Require Import List Bool ZArith QArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions CacheLRU LRSemantics
 AssemblyValueSemantics AssemblyValues AssemblyOrderSemantics AssemblyOrderValues
 MachineRoundCore CollectingSlots CollectingCache CollectingRound ComparisonRound
 CollectingComparisonStages CollectingBranchBoundary BranchDecodeValues BranchFlagDependencies AssemblyMemoryCFG AssemblyWordMemory MemoryPipelineEffects MemoryPipelineRound CfgCollecting
 MachineComparisonCommit CfgRound.
Import ListNotations.
Set Implicit Arguments.

Definition amemory_issue p model core :=
 let occurrence:=InstructionOccurrence (collecting_next_issue core) (collecting_fetch_pc core) in
 match memory_cfg_image p (collecting_fetch_pc core) with
 | None=>RoundCoreSuccess [collecting_idle_issue core]
 | Some ins=>match occurrence_pc (Some occurrence) with
   | PcUnknown _=>RoundCoreUnknown RoundUnsupportedAddress
   | PcOperand sequential=>if memory_pipeline_supported ins then
     let post:=cache_must_access Z.eq_dec (round_core_model_capacity model) (fun pc:Z=>pc)
       (collecting_cache core) (collecting_fetch_pc core) in
     RoundCoreSuccess (map (fun hit:bool=>CollectingIssue
       (CollectingActive (CollectingTask occurrence sequential (if hit then RoundDI else RoundMissFI)
       (collecting_capture core occurrence) [] post)) (Some occurrence) hit post sequential)
       (collecting_cache_outcomes (collecting_cache core) (collecting_fetch_pc core)))
     else RoundCoreUnknown RoundUnsupportedInstruction end end.
Definition amemory_branch p a core decode index task :=
 match collecting_task_phase task with
 | RoundMissFI=>RoundCoreSuccess [CollectingSlotOutput (CollectingActive (collecting_task_phase_set task RoundDI)) None]
 | RoundDI=>if machine_round_chosen decode index && memory_pipeline_flags_clear p
   (occurrence_number (collecting_task_occurrence task)) (acfg_shape core) then
   match branch_value_targets (memory_pipeline_order_image p) (collecting_task_occurrence task) a with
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
Definition amemory_other_slot p model a core index slot :=
 let decode:=collecting_decode_index (collecting_core_slots core) in
 match slot with
 | CollectingReusable _=>RoundCoreSuccess [CollectingSlotOutput slot None]
 | CollectingActive task=>match memory_cfg_image p (occurrence_address(collecting_task_occurrence task)) with
 | None=>RoundCoreUnknown RoundMissingInstruction
 | Some(MemoryCfgOrder(OrderBranch _ _))=>amemory_branch p a core decode index task
 | Some ins=>match memory_pipeline_keys ins with
 | None=>RoundCoreUnknown RoundUnsupportedInstruction
 | Some keys=>match collecting_task_phase task with
 | RoundDI=>RoundCoreSuccess [CollectingSlotOutput
   (if machine_round_chosen decode index && memory_pipeline_clear p (acfg_shape core) keys
    then CollectingActive(collecting_task_decoded core task) else slot) None]
 | RoundMEM=>RoundCoreUnknown RoundSimultaneousRetirement
 | _=>match ins with
 | MemoryCfgOrder(OrderBase ordinary)=>match order_comparison ordinary with
   | Some _=>acfg_single(collecting_comparison_stage (memory_pipeline_order_image p) core None index task keys)
   | None=>acfg_single(collecting_advance_slot model core None index slot) end
 | MemoryCfgOrder(OrderBranch _ _)=>RoundCoreUnknown RoundUnsupportedInstruction
 | MemoryCfgAccess _=>match collecting_task_phase task with
   | RoundMissFI=>RoundCoreSuccess [CollectingSlotOutput(CollectingActive(collecting_task_phase_set task RoundDI)) None]
   | RoundEX=>RoundCoreSuccess [CollectingSlotOutput(CollectingActive(CollectingTask
      (collecting_task_occurrence task) (collecting_task_sequential_pc task) RoundMEM
      (collecting_task_operands task) [] (collecting_task_cache task))) None]
   | _=>RoundCoreUnknown RoundInvalidTask end end end end end end.
Definition amemory_slot p model a core retiring retired index slot :=
 if machine_round_chosen retiring index then
 RoundCoreSuccess [CollectingSlotOutput (CollectingReusable RoundOldDone) retired]
 else amemory_other_slot p model a core index slot.
Definition amemory_assemble p model (a:memory_cfg_annotation) core (next:memory_cfg_annotation) retiring retired selected :=
 let chosen:=collecting_reuse_index (collecting_core_slots core) in
 let issues:=match selected,chosen with
 | None,Some _=>amemory_issue p model core
 | _,_=>RoundCoreSuccess [collecting_idle_issue core] end in
 match issues,
 amemory_slot p model (fst a) core retiring retired 0 (collecting_slot0 (collecting_core_slots core)),
 amemory_slot p model (fst a) core retiring retired 1 (collecting_slot1 (collecting_core_slots core)),
 amemory_slot p model (fst a) core retiring retired 2 (collecting_slot2 (collecting_core_slots core)) with
 | RoundCoreSuccess fresh,RoundCoreSuccess first,RoundCoreSuccess second,RoundCoreSuccess third=>
   RoundCoreSuccess (flat_map (fun issue=>flat_map (fun x=>flat_map (fun y=>map (fun z=>
   (next,acfg_control_finish selected retiring (fst next)
    (collecting_publish_preparation core chosen issue x y z retired))) third) second) first) fresh)
 | RoundCoreUnknown reason,_,_,_ | _,RoundCoreUnknown reason,_,_
 | _,_,RoundCoreUnknown reason,_ | _,_,_,RoundCoreUnknown reason=>RoundCoreUnknown reason end.

(* Architectural memory effects are evaluated from the independently checked
   current memory, never from an old fetch/decode memory snapshot. *)
Definition amemory_retirements p (a:memory_cfg_annotation) core index :=
 match nth_error(collecting_slot_list(collecting_core_slots core)) index with
 | Some(CollectingActive task)=>
 if machine_round_phase_eqb(collecting_task_phase task) RoundMEM &&
 comparison_retirement_oldest
   (MachineRoundTask (collecting_task_occurrence task) (collecting_task_sequential_pc task)
    (collecting_task_phase task) (fun _=>0%Z) [] (fun _=>None))
   (collecting_slots_shape(collecting_core_slots core)) &&
 Z.eqb(branch_value_pc(fst a))(occurrence_address(collecting_task_occurrence task)) then
 match memory_cfg_outputs p a with
 | None=>RoundCoreUnknown RoundUnsupportedInstruction
 | Some nexts=>RoundCoreSuccess(map(fun next=>(next,CollectingRetirement
   (acfg_commit_registers
     (acfg_retirement_base (memory_pipeline_order_image p) (fst a) core task) (fst next))
   (RoundRetireObservation(collecting_task_occurrence task)(branch_value_pc(fst next))
    (collecting_task_cache task)))) nexts) end
 else RoundCoreUnknown RoundInvalidTask
 | _=>RoundCoreUnknown RoundInvalidTask end.
Definition amemory_prepare p parameters (a:memory_cfg_annotation) core :=
 let model:=comparison_round_model (memory_pipeline_order_image p) parameters in
 let shaped:=acfg_shape core in
 let selected:=cfg_selected_control (memory_pipeline_order_image p) (acfg_location(fst a)) shaped in
 let safe:=match selected with None=>true | Some index=>
 match nth_error(machine_round_slot_list(round_core_slots shaped)) index with
 | Some(RoundActive task)=>comparison_retirement_oldest task (round_core_slots shaped)
 | _=>false end end in
 if safe then
 let retiring:=machine_round_find_slot cfg_mem (machine_round_slot_list(round_core_slots shaped)) 0 in
 match retiring with
 | None=>amemory_assemble p model a core a None None selected
 | Some index=>match amemory_retirements p a core index with
   | RoundCoreUnknown reason=>RoundCoreUnknown reason
   | RoundCoreSuccess nexts=>acfg_concat(fun item=>
       amemory_assemble p model a core (fst item) retiring (Some(snd item)) selected) nexts end end
 else RoundCoreUnknown RoundInvalidTask.
