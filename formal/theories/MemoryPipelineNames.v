(* SPDX-License-Identifier: BSD-3-Clause
   Order-preserving occurrence coordinates for the integrated CFG transition.
   Source addresses, architectural state, buffered effects and clocks are not
   renamed. No traversal evidence or producer origin is a premise. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity MachineOwnership MachineInstructions
 MachineRoundCore MachineOccurrenceNames MachineOccurrenceArbitration MachineOccurrenceTransition
 AssemblyValueSemantics AssemblyOrderSemantics ComparisonRound MachineComparisonCommit
 BranchControlEffects BranchFlagDependencies CollectingBranchBoundary CollectingNormalized CfgRound CfgOccurrenceNames AssemblyMemoryCFG AssemblyWordMemory
 MemoryPipelineEffects MemoryPipelineRound.
Import ListNotations.
Set Implicit Arguments.

Lemma memory_rename_flags_clear p f core selected :
 round_name_order f core -> In selected(round_naming_support core) ->
 memory_pipeline_flags_clear p (f selected)(round_rename_core f core)=memory_pipeline_flags_clear p selected core.
Proof.
 intros Ho Hselected; unfold memory_pipeline_flags_clear.
 cbn [round_rename_core round_core_slots]; rewrite cfg_rename_slot_list,cfg_forallb_map.
 apply cfg_forallb_ext; intros [reuse|task] Hin; [reflexivity|].
 cbn [round_rename_slot round_rename_task round_core_task_occurrence rename_occurrence occurrence_number occurrence_address].
 rewrite(cfg_order_ltb Ho (@cfg_live_name core task Hin) Hselected); reflexivity.
Qed.
Lemma memory_rename_reservations p f slot :
 memory_pipeline_reservations p (round_rename_slot f slot)=memory_pipeline_reservations p slot.
Proof.
 destruct slot; [reflexivity|]; unfold memory_pipeline_reservations.
 cbn [round_rename_slot round_rename_task round_core_task_phase round_core_task_occurrence rename_occurrence occurrence_address]; reflexivity.
Qed.
Lemma memory_rename_clear p f core keys :
 memory_pipeline_clear p (round_rename_core f core) keys=memory_pipeline_clear p core keys.
Proof.
 unfold memory_pipeline_clear; cbn [round_rename_core round_core_slots].
 rewrite cfg_rename_slot_list,cfg_forallb_map; apply cfg_forallb_ext; intros slot _.
 now rewrite memory_rename_reservations.
Qed.
Theorem memory_rename_branch p f state core decode index task :
 round_name_order f core -> In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
 memory_pipeline_branch p state (round_rename_core f core) decode index (round_rename_task f task) =
 round_result_map (round_rename_output f) (memory_pipeline_branch p state core decode index task).
Proof.
 intros Ho Htask. unfold memory_pipeline_branch.
 cbn [round_rename_task round_rename_core round_core_task_phase round_core_task_occurrence round_core_slots rename_occurrence occurrence_number].
 rewrite memory_rename_flags_clear by (auto using cfg_live_name).
 destruct (round_core_task_phase task); try reflexivity.
 destruct (machine_round_chosen decode index && memory_pipeline_flags_clear p
 (occurrence_number (round_core_task_occurrence task)) core); [|reflexivity].
 rewrite cfg_rename_branch_effect.
 destruct (branch_decode_effect (memory_pipeline_order_image p) (round_core_task_occurrence task) state) as [[captured next]|]; [|reflexivity].
 cbn [round_result_map round_rename_output machine_round_output_slot machine_round_output_retirement round_rename_slot].
 rewrite round_rename_capture. reflexivity.
Qed.

Theorem memory_rename_other p model f state core index slot :
 round_name_order f core -> In slot(machine_round_slot_list(round_core_slots core)) ->
 memory_pipeline_other_slot p model state (round_rename_core f core) index (round_rename_slot f slot)=
 round_result_map(round_rename_output f)(memory_pipeline_other_slot p model state core index slot).
Proof.
 intros Ho Hin; destruct slot as [reuse|task]; [reflexivity|].
 unfold memory_pipeline_other_slot; cbn [round_rename_slot round_rename_task round_core_task_occurrence rename_occurrence occurrence_address round_core_slots round_rename_core].
 rewrite round_rename_decode by exact Ho.
 destruct(memory_cfg_image p (occurrence_address(round_core_task_occurrence task))) as [[ins|ins]|]; [| |reflexivity].
 - destruct ins as [ordinary|condition target].
   + destruct(memory_pipeline_keys(MemoryCfgOrder(OrderBase ordinary))) as [keys|]; [|reflexivity].
     cbn [round_rename_task round_core_task_phase]; rewrite memory_rename_clear.
     destruct(round_core_task_phase task); try(apply cfg_rename_base_stage); try reflexivity.
     destruct(machine_round_chosen(machine_round_decode_index(round_core_slots core)) index && memory_pipeline_clear p core keys); [|reflexivity].
     unfold machine_round_task_decoded; cbn [round_rename_task round_core_task_occurrence].
     rewrite round_rename_capture; reflexivity.
   + apply memory_rename_branch; assumption.
 - destruct(memory_pipeline_keys(MemoryCfgAccess ins)) as [keys|]; [|reflexivity].
   cbn [round_rename_task round_core_task_phase]; rewrite memory_rename_clear.
   destruct(round_core_task_phase task); try reflexivity.
   destruct(machine_round_chosen(machine_round_decode_index(round_core_slots core)) index && memory_pipeline_clear p core keys); [|reflexivity].
   unfold machine_round_task_decoded; cbn [round_rename_task round_core_task_occurrence].
   rewrite round_rename_capture; reflexivity.
Qed.
Theorem memory_rename_slot p model f state core retiring retired index slot :
 round_name_order f core -> In slot(machine_round_slot_list(round_core_slots core)) ->
 memory_pipeline_slot p model state (round_rename_core f core) retiring
 (option_map(round_rename_retirement f)retired) index (round_rename_slot f slot)=
 round_result_map(round_rename_output f)(memory_pipeline_slot p model state core retiring retired index slot).
Proof.
 intros Ho Hin; unfold memory_pipeline_slot; destruct(machine_round_chosen retiring index); [reflexivity|].
 apply memory_rename_other; assumption.
Qed.
Lemma memory_rename_issue p model f core :
 memory_pipeline_issue p model (round_rename_core f core) =
 round_result_map (round_rename_issue f) (memory_pipeline_issue p model core).
Proof.
 unfold memory_pipeline_issue; cbn [round_rename_core round_core_next_issue round_core_fetch_pc].
 destruct (memory_cfg_image p (round_core_fetch_pc core)); [|reflexivity].
 change (InstructionOccurrence (f (round_core_next_issue core)) (round_core_fetch_pc core)) with
 (rename_occurrence f (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))).
 rewrite rename_preserves_pc. destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))); [|reflexivity].
 destruct (memory_pipeline_supported m); [|reflexivity].
 rewrite round_rename_capture. reflexivity.
Qed.

Theorem memory_rename_assemble p model f state core next retiring retired selected :
 round_name_order f core -> f (S (round_core_next_issue core)) = S (f (round_core_next_issue core)) ->
 memory_pipeline_assemble p model state (round_rename_core f core) next retiring
   (option_map (round_rename_retirement f) retired) selected =
 round_result_map (fun result=>(fst result,round_rename_prepared f (snd result)))
   (memory_pipeline_assemble p model state core next retiring retired selected).
Proof.
 intros Ho Hfresh. unfold memory_pipeline_assemble.
 cbn [round_rename_core round_core_slots]. rewrite round_rename_reuse.
 assert (Hi: match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>memory_pipeline_issue p model (round_rename_core f core)
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
 (round_core_cache (round_rename_core f core)) (round_core_fetch_pc (round_rename_core f core))) end =
 round_result_map (round_rename_issue f) (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>memory_pipeline_issue p model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
 (round_core_cache core) (round_core_fetch_pc core)) end)).
 { destruct selected; destruct (machine_round_reuse_index (round_core_slots core)); try reflexivity. apply memory_rename_issue. }
 rewrite Hi. cbn [round_rename_slots round_core_slot0 round_core_slot1 round_core_slot2].
 rewrite !memory_rename_slot by (auto; unfold machine_round_slot_list; simpl; auto).
 destruct (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>memory_pipeline_issue p model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end); [|reflexivity].
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 0 (round_core_slot0 (round_core_slots core)));
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 1 (round_core_slot1 (round_core_slots core)));
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 2 (round_core_slot2 (round_core_slots core))); try reflexivity.
 cbn [round_result_map fst snd]. rewrite round_rename_publish by exact Hfresh.
 rewrite cfg_rename_finish. reflexivity.
Qed.
Theorem memory_rename_retirement p model f state core index :
 round_name_order f core ->
 memory_pipeline_retirement p model state (round_rename_core f core) index=
 option_map(fun result=>(fst result,round_rename_retirement f (snd result)))
 (memory_pipeline_retirement p model state core index).
Proof.
 intro Ho; unfold memory_pipeline_retirement.
 cbn [round_rename_core round_core_slots]; rewrite cfg_rename_nth.
 destruct(nth_error(machine_round_slot_list(round_core_slots core)) index) as [[reuse|task]|] eqn:Hslot; try reflexivity.
 cbn [option_map round_rename_slot]; rewrite cfg_rename_oldest by(auto; now apply nth_error_In in Hslot).
 cbn [round_rename_task round_core_task_phase round_core_task_occurrence rename_occurrence occurrence_address round_core_task_operands].
 destruct(machine_round_phase_eqb(round_core_task_phase task) RoundMEM && comparison_retirement_oldest task (round_core_slots core) &&
 Z.eqb(order_pc(fst state))(occurrence_address(round_core_task_occurrence task))); [|reflexivity].
 destruct(memory_cfg_image p (order_pc(fst state))) as [[ins|ins]|]; [| |reflexivity].
 - rewrite cfg_rename_retirement by exact Ho.
   destruct(cfg_retirement (memory_pipeline_order_image p) model (fst state) core index) as [[next retired]|]; reflexivity.
 - destruct(memory_pipeline_operands_agree ins (round_core_task_operands task)(fst state)); [|reflexivity].
   destruct(memory_buffered_next (memory_cfg_size p) ins (round_core_task_operands task)(fst state)(snd state)) as [[next mem]|]; reflexivity.
Qed.

Theorem memory_rename_prepare p parameters f state core :
 round_name_order f core -> f (S (round_core_next_issue core)) = S (f (round_core_next_issue core)) ->
 memory_pipeline_prepare p parameters state (round_rename_core f core) =
 round_result_map (fun result=>(fst result,round_rename_prepared f (snd result)))
   (memory_pipeline_prepare p parameters state core).
Proof.
 intros Ho Hfresh. unfold memory_pipeline_prepare. rewrite cfg_rename_selected.
 rewrite cfg_rename_control_safe by exact Ho. rewrite cfg_rename_retiring.
 destruct (match cfg_selected_control (memory_pipeline_order_image p) (fst state) core with None=>true | Some index=>
  match nth_error (machine_round_slot_list (round_core_slots core)) index with
  | Some (RoundActive task)=>comparison_retirement_oldest task (round_core_slots core)
  | _=>false end end); [|reflexivity].
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - rewrite memory_rename_retirement by exact Ho.
   destruct (memory_pipeline_retirement p (comparison_round_model (memory_pipeline_order_image p) parameters) state core index) as [[next retired]|]; [|reflexivity].
   cbn [option_map fst snd].
   change (Some (round_rename_retirement f retired)) with (option_map (round_rename_retirement f) (Some retired)).
   now apply memory_rename_assemble.
 - change (@None machine_round_retirement) with (option_map (round_rename_retirement f) None) at 1.
   now apply memory_rename_assemble.
Qed.

Theorem memory_normalize_prepare p parameters state core :
 (forall n, In n (round_live_names core) -> (n < round_core_next_issue core)%nat) ->
 let extended := round_extend_names (round_canonical_names core) (round_core_next_issue core) in
 memory_pipeline_prepare p parameters state (round_normalize_names core) =
 round_result_map (fun result=>(fst result,round_rename_prepared extended (snd result)))
   (memory_pipeline_prepare p parameters state core).
Proof.
 intros Hbounded extended.
 assert (E:round_normalize_names core=round_rename_core extended core).
 { unfold round_normalize_names. apply cfg_rename_core_ext. intros n [<-|Hin].
   - unfold extended. rewrite round_extend_existing by apply Nat.le_refl. reflexivity.
   - unfold extended. rewrite round_extend_existing by (specialize (Hbounded n Hin); lia). reflexivity. }
 rewrite E. apply memory_rename_prepare.
 - intros i j Hi Hj Hlt. unfold extended. apply (round_extend_order (@round_canonical_order core) Hbounded); auto; now right.
 - unfold extended. rewrite round_extend_fresh,round_extend_existing by apply Nat.le_refl. reflexivity.
Qed.
