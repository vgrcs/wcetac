(* SPDX-License-Identifier: BSD-3-Clause
   Architectural visits projected from actual retirement selection, never from
   state inequality. A branch to itself still contributes one source step. *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import AssemblyOrderSemantics MachineRoundCore ComparisonRound
 MachineComparisonCommit CfgRound CfgLocalTiming CfgSourceProjection AssemblyMemoryCFG MemoryPipelineRound MemoryPipelineTiming.
Import ListNotations.

Lemma memory_pipeline_prepare_commit_classification program parameters state core published prepared :
 memory_pipeline_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 if cfg_commits core then memory_cfg_next program state=Some published else published=state.
Proof.
 unfold memory_pipeline_prepare,cfg_commits.
 destruct (match cfg_selected_control (memory_pipeline_order_image program) (fst state) core with
 | None=>true | Some index=>match nth_error (machine_round_slot_list (round_core_slots core)) index with
 | Some (RoundActive task)=>comparison_retirement_oldest task (round_core_slots core)
 | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (memory_pipeline_retirement program (comparison_round_model (memory_pipeline_order_image program) parameters) state core index)
   as [[next retired]|] eqn:Hretire; try discriminate.
   intro H; pose proof (@memory_pipeline_assemble_architecture _ _ _ _ _ _ _ _ _ _ H) as ->.
   eapply memory_pipeline_retirement_architectural; exact Hretire.
 - intro H; eapply memory_pipeline_assemble_architecture; exact H.
Qed.

(* Visits are source PCs before each committed step, including repeated PCs. *)
Inductive memory_source_visits program : memory_cfg_state -> list Z -> memory_cfg_state -> Prop :=
| MemorySourceVisitsNil state : memory_source_visits program state [] state
| MemorySourceVisitsCons state next visits final :
 memory_cfg_next program state=Some next -> memory_source_visits program next visits final ->
 memory_source_visits program state (order_pc(fst state)::visits) final.

Inductive memory_trace_visits program parameters delay :
 (memory_cfg_state * machine_round_core) -> list Z -> (memory_cfg_state * machine_round_core) -> Prop :=
| MemoryTraceVisitsNil state : memory_trace_visits program parameters delay state [] state
| MemoryTraceVisitsCons before clock label events middle middleClock visits after :
 memory_completed_update program parameters delay before clock label events middle middleClock ->
 memory_trace_visits program parameters delay middle visits after ->
 memory_trace_visits program parameters delay before
 (if cfg_commits (snd before) then order_pc(fst(fst before))::visits else visits) after.

Theorem memory_completed_trace_has_visits program parameters delay before clock labels events after finish :
 memory_completed_trace program parameters delay before clock labels events after finish ->
 exists visits,memory_trace_visits program parameters delay before visits after.
Proof.
 intro H; induction H.
 - exists []; constructor.
 - destruct IHmemory_completed_trace as [visits Hvisits].
   eexists; econstructor; eauto.
Qed.

Theorem memory_trace_visits_source_sound program parameters delay before visits after :
 memory_trace_visits program parameters delay before visits after ->
 memory_source_visits program (fst before) visits (fst after).
Proof.
 intro H; induction H; [constructor|].
 assert (Hstep:if cfg_commits (snd before) then memory_cfg_next program (fst before)=Some(fst middle)
 else fst middle=fst before).
 { inversion H; subst; eapply memory_pipeline_prepare_commit_classification; eauto. }
 destruct (cfg_commits (snd before)).
 - econstructor; eauto.
 - rewrite <-Hstep; exact IHmemory_trace_visits.
Qed.
