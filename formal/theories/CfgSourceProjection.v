(* SPDX-License-Identifier: BSD-3-Clause
   Architectural visits projected from actual retirement selection, never from
   state inequality. A branch to itself still contributes one source step. *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import AssemblyOrderSemantics MachineRoundCore ComparisonRound
 MachineComparisonCommit CfgRound CfgLocalTiming.
Import ListNotations.

Definition cfg_commits core :=
 match machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0 with
 | Some _=>true | None=>false end.

Lemma cfg_prepare_commit_classification program parameters state core published prepared :
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 if cfg_commits core then order_step program state published else published=state.
Proof.
 unfold cfg_prepare,cfg_commits.
 destruct (match cfg_selected_control program state core with
 | None=>true | Some index=>match nth_error (machine_round_slot_list (round_core_slots core)) index with
 | Some (RoundActive task)=>comparison_retirement_oldest task (round_core_slots core)
 | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (cfg_retirement program (comparison_round_model program parameters) state core index)
   as [[next retired]|] eqn:Hretire; try discriminate.
   intro H; pose proof (@cfg_assemble_architecture _ _ _ _ _ _ _ _ _ _ H) as ->.
   eapply cfg_retirement_architectural; exact Hretire.
 - intro H; eapply cfg_assemble_architecture; exact H.
Qed.

(* Visits are source PCs before each committed step, including repeated PCs. *)
Inductive cfg_source_visits program : order_state -> list Z -> order_state -> Prop :=
| CfgSourceVisitsNil state : cfg_source_visits program state [] state
| CfgSourceVisitsCons state next visits final :
 order_step program state next -> cfg_source_visits program next visits final ->
 cfg_source_visits program state (order_pc state::visits) final.

Inductive cfg_trace_visits program parameters delay :
 (order_state * machine_round_core) -> list Z -> (order_state * machine_round_core) -> Prop :=
| CfgTraceVisitsNil state : cfg_trace_visits program parameters delay state [] state
| CfgTraceVisitsCons before clock label events middle middleClock visits after :
 cfg_completed_update program parameters delay before clock label events middle middleClock ->
 cfg_trace_visits program parameters delay middle visits after ->
 cfg_trace_visits program parameters delay before
 (if cfg_commits (snd before) then order_pc (fst before)::visits else visits) after.

Theorem cfg_completed_trace_has_visits program parameters delay before clock labels events after finish :
 cfg_completed_trace program parameters delay before clock labels events after finish ->
 exists visits,cfg_trace_visits program parameters delay before visits after.
Proof.
 intro H; induction H.
 - exists []; constructor.
 - destruct IHcfg_completed_trace as [visits Hvisits].
   eexists; econstructor; eauto.
Qed.

Theorem cfg_trace_visits_source_sound program parameters delay before visits after :
 cfg_trace_visits program parameters delay before visits after ->
 cfg_source_visits program (fst before) visits (fst after).
Proof.
 intro H; induction H; [constructor|].
 assert (Hstep:if cfg_commits (snd before) then order_step program (fst before) (fst middle)
 else fst middle=fst before).
 { inversion H; subst; eapply cfg_prepare_commit_classification; eauto. }
 destruct (cfg_commits (snd before)).
 - econstructor; eauto.
 - rewrite <-Hstep; exact IHcfg_trace_visits.
Qed.
