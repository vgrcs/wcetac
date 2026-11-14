(* SPDX-License-Identifier: BSD-3-Clause
   Timed completion of the same executable CFG update. The independent local
   pending-service contract is explicit; there is no LR recurrence here. *)
From Stdlib Require Import List QArith Qminmax.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore
 CollectingTimedRound LocalRoundTiming AssemblyMemoryCFG MemoryPipelineRound MemoryPipelineOperands.
Import ListNotations.
Local Open Scope Q_scope.

Inductive memory_completed_update program parameters delay :
 (memory_cfg_state * machine_round_core) -> Q -> local_round_label -> list machine_round_observation ->
 (memory_cfg_state * machine_round_core) -> Q -> Prop :=
| MemoryCompletedUpdate state core clock next prepared finish :
 memory_pipeline_prepare program parameters state core=RoundCoreSuccess (next,prepared) ->
 local_round_step delay clock (machine_local_prepared_label prepared) finish ->
 memory_completed_update program parameters delay (state,core) clock
 (machine_local_prepared_label prepared) (machine_round_prepared_events prepared)
 (next,machine_round_prepared_after prepared) finish.

Definition memory_running_update program parameters delay before clock label events after finish :=
 memory_cfg_image program (order_pc (fst(fst before)))<>None /\
 memory_completed_update program parameters delay before clock label events after finish.

Theorem memory_pending_update_completion program parameters delay state core clock next prepared
 (pending:nat -> Q -> Prop) (departure:nat -> Q -> Q -> Prop) :
 local_pending_service pending departure delay ->
 memory_pipeline_prepare program parameters state core=RoundCoreSuccess (next,prepared) ->
 (machine_local_prepared_label prepared=LocalCacheMiss -> pending (round_core_next_request core) clock) ->
 exists finish,memory_completed_update program parameters delay (state,core) clock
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
Theorem memory_completed_update_charge program parameters delay before clock label events after finish :
 memory_completed_update program parameters delay before clock label events after finish ->
 finish-clock <= local_round_charge delay label.
Proof. intro H; inversion H; subst; eapply local_round_charge_sound; eauto. Qed.
Theorem memory_completed_update_architectural program parameters delay before clock label events after finish :
 memory_completed_update program parameters delay before clock label events after finish ->
 fst after=fst before \/ memory_cfg_next program (fst before)=Some(fst after).
Proof. intro H; inversion H; subst; eapply memory_pipeline_prepare_architectural; eauto. Qed.
Inductive memory_completed_trace program parameters delay :
 (memory_cfg_state * machine_round_core) -> Q -> list local_round_label -> list machine_round_observation ->
 (memory_cfg_state * machine_round_core) -> Q -> Prop :=
| MemoryCompletedTraceNil state clock : memory_completed_trace program parameters delay state clock [] [] state clock
| MemoryCompletedTraceCons before clock label events middle middleClock labels rest after finish :
 memory_completed_update program parameters delay before clock label events middle middleClock ->
 memory_completed_trace program parameters delay middle middleClock labels rest after finish ->
 memory_completed_trace program parameters delay before clock (label::labels) (events++rest) after finish.
Inductive memory_running_trace program parameters delay :
 (memory_cfg_state * machine_round_core) -> Q -> list local_round_label -> list machine_round_observation ->
 (memory_cfg_state * machine_round_core) -> Q -> Prop :=
| MemoryRunningTraceNil state clock : memory_running_trace program parameters delay state clock [] [] state clock
| MemoryRunningTraceCons before clock label events middle middleClock labels rest after finish :
 memory_running_update program parameters delay before clock label events middle middleClock ->
 memory_running_trace program parameters delay middle middleClock labels rest after finish ->
 memory_running_trace program parameters delay before clock (label::labels) (events++rest) after finish.
Theorem memory_running_trace_completed program parameters delay before clock labels events after finish :
 memory_running_trace program parameters delay before clock labels events after finish ->
 memory_completed_trace program parameters delay before clock labels events after finish.
Proof. intro H; induction H; [constructor|econstructor; [exact (proj2 H)|exact IHmemory_running_trace]]. Qed.

Theorem memory_completed_trace_clock program parameters delay before clock labels events after finish :
 memory_completed_trace program parameters delay before clock labels events after finish ->
 local_round_trace delay clock labels finish.
Proof. intro H; induction H; [constructor|econstructor; [inversion H; subst; eassumption|exact IHmemory_completed_trace]]. Qed.
Theorem memory_completed_trace_charge program parameters delay before clock labels events after finish :
 memory_completed_trace program parameters delay before clock labels events after finish ->
 finish-clock <= local_round_charge_sum delay labels.
Proof. intro H; apply local_round_charge_telescoping; eapply memory_completed_trace_clock; exact H. Qed.
From Stdlib Require Import Relation_Operators.
Theorem memory_completed_trace_erases program parameters delay before clock labels events after finish :
 memory_completed_trace program parameters delay before clock labels events after finish ->
 clos_refl_trans _ (memory_successful_step program parameters) before after.
Proof.
 intro H; induction H; [apply rt_refl|].
 eapply rt_trans with (y:=middle); [apply rt_step; inversion H; subst; eexists; split; [eassumption|reflexivity]|exact IHmemory_completed_trace].
Qed.
