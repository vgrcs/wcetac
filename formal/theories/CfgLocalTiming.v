(* SPDX-License-Identifier: BSD-3-Clause
   Timed completion of the same executable CFG update. The independent local
   pending-service contract is explicit; there is no LR recurrence here. *)
From Stdlib Require Import List QArith Qminmax.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore CfgRound CfgRetirementEvents CfgLiveUniqueness CfgPipelineOrder
 CollectingTimedRound LocalRoundTiming.
Import ListNotations.
Local Open Scope Q_scope.

Inductive cfg_completed_update program parameters delay :
 (order_state * machine_round_core) -> Q -> local_round_label -> list machine_round_observation ->
 (order_state * machine_round_core) -> Q -> Prop :=
| CfgCompletedUpdate state core clock next prepared finish :
 cfg_prepare program parameters state core=RoundCoreSuccess (next,prepared) ->
 local_round_step delay clock (machine_local_prepared_label prepared) finish ->
 cfg_completed_update program parameters delay (state,core) clock
 (machine_local_prepared_label prepared) (machine_round_prepared_events prepared)
 (next,machine_round_prepared_after prepared) finish.

Definition cfg_running_update program parameters delay before clock label events after finish :=
 program (order_pc (fst before))<>None /\
 cfg_completed_update program parameters delay before clock label events after finish.

Theorem cfg_pending_update_completion program parameters delay state core clock next prepared
 (pending:nat -> Q -> Prop) (departure:nat -> Q -> Q -> Prop) :
 local_pending_service pending departure delay ->
 cfg_prepare program parameters state core=RoundCoreSuccess (next,prepared) ->
 (machine_local_prepared_label prepared=LocalCacheMiss -> pending (round_core_next_request core) clock) ->
 exists finish,cfg_completed_update program parameters delay (state,core) clock
 (machine_local_prepared_label prepared) (machine_round_prepared_events prepared)
 (next,machine_round_prepared_after prepared) finish.
Proof.
 intros Hservice Hprepare Hpending.
 destruct (machine_local_prepared_label prepared) eqn:Hlabel.
 - exists (clock+1); rewrite <-Hlabel; constructor; [exact Hprepare|rewrite Hlabel; constructor].
 - exists (clock+1); rewrite <-Hlabel; constructor; [exact Hprepare|rewrite Hlabel; constructor].
 - destruct (local_pending_service_completed_round (round_core_next_request core) clock Hservice (Hpending eq_refl)) as [finish [Hdeparture Hround]].
   exists (Qmax (clock+1) finish); rewrite <-Hlabel; constructor; [exact Hprepare|rewrite Hlabel; exact Hround].
Qed.
Theorem cfg_completed_update_charge program parameters delay before clock label events after finish :
 cfg_completed_update program parameters delay before clock label events after finish ->
 finish-clock <= local_round_charge delay label.
Proof. intro H; inversion H; subst; eapply local_round_charge_sound; eauto. Qed.
Theorem cfg_completed_update_architectural program parameters delay before clock label events after finish :
 cfg_completed_update program parameters delay before clock label events after finish ->
 fst after=fst before \/ order_step program (fst before) (fst after).
Proof. intro H; inversion H; subst; eapply cfg_prepare_architectural; eauto. Qed.
Theorem cfg_completed_mem_observed program parameters delay state core clock label events after finish index task :
 cfg_live_unique core -> cfg_phase_serial_unique RoundMEM core ->
 (forall key,(key<15)%nat -> round_core_registers core key=loop_registers (order_core state) key) ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 cfg_completed_update program parameters delay (state,core) clock label events after finish ->
 order_step program state (fst after) /\
 In (RoundRetireObservation (round_core_task_occurrence task) (order_pc (fst after)) (round_core_task_cache task)) events.
Proof.
 intros Hunique Hphase Hcoherent Hslot Hmem Hupdate; inversion Hupdate; subst.
 eapply cfg_mem_update_records_retirement; eauto.
Qed.

Inductive cfg_completed_trace program parameters delay :
 (order_state * machine_round_core) -> Q -> list local_round_label -> list machine_round_observation ->
 (order_state * machine_round_core) -> Q -> Prop :=
| CfgCompletedTraceNil state clock : cfg_completed_trace program parameters delay state clock [] [] state clock
| CfgCompletedTraceCons before clock label events middle middleClock labels rest after finish :
 cfg_completed_update program parameters delay before clock label events middle middleClock ->
 cfg_completed_trace program parameters delay middle middleClock labels rest after finish ->
 cfg_completed_trace program parameters delay before clock (label::labels) (events++rest) after finish.
Inductive cfg_running_trace program parameters delay :
 (order_state * machine_round_core) -> Q -> list local_round_label -> list machine_round_observation ->
 (order_state * machine_round_core) -> Q -> Prop :=
| CfgRunningTraceNil state clock : cfg_running_trace program parameters delay state clock [] [] state clock
| CfgRunningTraceCons before clock label events middle middleClock labels rest after finish :
 cfg_running_update program parameters delay before clock label events middle middleClock ->
 cfg_running_trace program parameters delay middle middleClock labels rest after finish ->
 cfg_running_trace program parameters delay before clock (label::labels) (events++rest) after finish.
Theorem cfg_running_trace_completed program parameters delay before clock labels events after finish :
 cfg_running_trace program parameters delay before clock labels events after finish ->
 cfg_completed_trace program parameters delay before clock labels events after finish.
Proof. intro H; induction H; [constructor|econstructor; [exact (proj2 H)|exact IHcfg_running_trace]]. Qed.

Theorem cfg_completed_trace_clock program parameters delay before clock labels events after finish :
 cfg_completed_trace program parameters delay before clock labels events after finish ->
 local_round_trace delay clock labels finish.
Proof. intro H; induction H; [constructor|econstructor; [inversion H; subst; eassumption|exact IHcfg_completed_trace]]. Qed.
Theorem cfg_completed_trace_charge program parameters delay before clock labels events after finish :
 cfg_completed_trace program parameters delay before clock labels events after finish ->
 finish-clock <= local_round_charge_sum delay labels.
Proof. intro H; apply local_round_charge_telescoping; eapply cfg_completed_trace_clock; exact H. Qed.
From Stdlib Require Import Relation_Operators.
From WcetProof Require Import CfgFreshness.
Theorem cfg_completed_trace_erases program parameters delay before clock labels events after finish :
 cfg_completed_trace program parameters delay before clock labels events after finish ->
 clos_refl_trans _ (cfg_successful_step program parameters) before after.
Proof.
 intro H; induction H; [apply rt_refl|].
 eapply rt_trans with (y:=middle); [apply rt_step; inversion H; subst; eexists; split; [eassumption|reflexivity]|exact IHcfg_completed_trace].
Qed.
