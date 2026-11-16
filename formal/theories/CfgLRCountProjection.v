(* SPDX-License-Identifier: BSD-3-Clause
   Erase LR timestamps to reuse structural count/progress proofs. The auxiliary
   local clock is existential and has no physical timing interpretation.
   Architectural states, cache/pipeline states and observations are unchanged. *)
From Stdlib Require Import List QArith Qminmax Lqa.
From WcetProof Require Import LocalRoundTiming MachineRoundCore CollectingTimedRound
 MachineLRObserved CfgLRFlow CfgLocalClosure CfgLocalTiming
 MemoryPipelineClosure MemoryPipelineTiming.
Import ListNotations.
Local Open Scope Q_scope.
Lemma lr_count_clock_exists clock label :
 exists finish,local_round_step 0 clock label finish.
Proof.
 destruct label.
 - exists (clock+1); constructor.
 - exists (clock+1); constructor.
 - exists (Qmax (clock+1) clock); constructor; lra.
Qed.

Theorem cfg_lr_count_projection p theta rho before service labels events after finish :
 cfg_lr_observed_trace p theta rho before service labels events after finish ->
 forall clock,exists last,
 cfg_running_trace (cfg_local_program p) (cfg_local_model p) 0
 before clock labels events after last.
Proof.
 intro Htrace; induction Htrace; intro clock.
 - exists clock; constructor.
 - destruct (lr_count_clock_exists clock (machine_local_prepared_label prepared))
   as [middleClock Hround].
   destruct (IHHtrace middleClock) as [last Hrest].
   exists last; econstructor; [|exact Hrest].
   split; [exact H|]. econstructor; eauto.
Qed.

Theorem memory_lr_count_projection p theta rho before service labels events after finish :
 memory_lr_observed_trace p theta rho before service labels events after finish ->
 forall clock,exists last,
 memory_running_trace (memory_local_program p) (memory_local_model p) 0
 before clock labels events after last.
Proof.
 intro Htrace; induction Htrace; intro clock.
 - exists clock; constructor.
 - destruct (lr_count_clock_exists clock (machine_local_prepared_label prepared))
   as [middleClock Hround].
   destruct (IHHtrace middleClock) as [last Hrest].
   exists last; econstructor; [|exact Hrest].
   split; [exact H|]. econstructor; eauto.
Qed.

From Stdlib Require Import Relation_Operators.
From WcetProof Require Import AssemblyValueSemantics AssemblyOrderSemantics AssemblyOrderValues
 AssemblyOrderTermination CfgFreshness CfgRoundCapacity AssemblyMemoryCFG AssemblyMemoryProgress
 MemoryPipelineOperands MemoryPipelineRoundCounting.
Theorem cfg_lr_checked_round_capacity p theta rho model file entry zero signed unsigned
 initial rows sites terms offsets upper ranks cap before service labels events after finish :
 order_total_check (cfg_local_program p) (cfg_local_exit p) initial rows sites terms offsets upper ranks cap=true ->
 order_gamma initial (fst before) ->
 clos_refl_trans _ (cfg_successful_step (cfg_local_program p) (cfg_local_model p))
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) before ->
 cfg_lr_observed_trace p theta rho before service labels events after finish ->
 (length labels<=cfg_total_round_capacity upper cap)%nat.
Proof.
 intros Hcheck Hg Hprefix Htrace.
 destruct (cfg_lr_count_projection _ _ _ _ _ _ _ _ _ Htrace 0) as [last Hprojection].
 eapply cfg_checked_round_capacity; eauto.
Qed.

Theorem memory_lr_checked_round_capacity p theta rho model file entry zero signed unsigned memory
 evidence sites terms offsets upper ranks cap before service labels events after finish :
 memory_total_check (memory_local_program p) evidence sites terms offsets upper ranks cap=true ->
 memory_cfg_gamma (memory_cfg_entry (memory_local_program p)) (fst before) ->
 clos_refl_trans _ (memory_successful_step (memory_local_program p) (memory_local_model p))
 ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry) before ->
 memory_lr_observed_trace p theta rho before service labels events after finish ->
 (length labels<=cfg_total_round_capacity upper cap)%nat.
Proof.
 intros Hcheck Hg Hprefix Htrace.
 destruct (memory_lr_count_projection _ _ _ _ _ _ _ _ _ Htrace 0) as [last Hprojection].
 eapply memory_checked_round_capacity; eauto.
Qed.
