(* SPDX-License-Identifier: BSD-3-Clause
   Fetch-only LR service for collecting aligned-word memory configurations.
   Data-memory effects remain those of the existing memory profile. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import AssemblyMemoryCFG MachineRoundCore
 CollectingRound CollectingFinite CollectingTimedRound LocalRoundTiming
 MemoryPipelineRound MemoryPipelineCollecting MemoryPipelineClosure
 MemoryPipelineInvariant MemoryPipelineTimingCoverage
 MachineServiceEvents MachineLRRequestSizes LRSemantics LRCalculatedTiming CfgLRTiming.
Import ListNotations.
Local Open Scope Q_scope.
Lemma memory_pipeline_prepared_service_event program parameters state core next prepared :
 memory_pipeline_prepare program parameters state core=RoundCoreSuccess(next,prepared) ->
 machine_service_event prepared=
 cfg_lr_label_event (round_core_model_request_size parameters) (machine_local_prepared_label prepared).
Proof.
 intro Hp. unfold machine_service_event,machine_local_prepared_label,collecting_timing_label.
 destruct (machine_round_prepared_request prepared) as [request|] eqn:Hr; simpl.
 - rewrite (memory_pipeline_prepare_request_size _ _ _ _ _ _ _ Hp Hr); reflexivity.
 - destruct (collecting_observes_fetch (machine_round_prepared_events prepared)); reflexivity.
Qed.

Definition memory_lr_timed_annotation := (memory_annotation*(Q*Q))%type.
Definition memory_lr_timed_gamma theta rho (a:memory_lr_timed_annotation)
 (s:(memory_cfg_state*machine_round_core)*lr_service_state) :=
 memory_normalized_gamma (fst a) (fst s) /\
 lr_service_clock (snd s)<=fst(snd a) /\
 lr_service_envelope theta rho (snd s)<=snd(snd a).

Definition memory_lr_decorate p theta rho clocks output : memory_lr_timed_annotation :=
 (fst output,lr_calculated_next (theta,rho) clocks
 (cfg_lr_label_event (round_core_model_request_size (memory_local_model p)) (snd output))).

Definition memory_lr_timing_successors p theta rho (a:memory_lr_timed_annotation) :=
 option_map (map (memory_lr_decorate p theta rho (snd a)))
 (memory_local_timing_successors p (fst a)).

Theorem memory_lr_timing_successors_contains p theta rho a outputs state core service next prepared finish :
 0<=theta -> 0<rho ->
 memory_cfg_admitted (memory_local_program p) (fst (fst a))=true ->
 memory_lr_timed_gamma theta rho a ((state,core),service) ->
 memory_lr_timing_successors p theta rho a=Some outputs ->
 memory_concrete_terminal p (state,core)=false ->
 memory_pipeline_prepare (memory_local_program p) (memory_local_model p) state core=RoundCoreSuccess(next,prepared) ->
 lr_service_step theta rho (machine_service_event prepared) service finish ->
 exists output, In output outputs /\
 memory_lr_timed_gamma theta rho output ((next,machine_round_prepared_after prepared),finish).
Proof.
 intros Ht Hr Had [Hg [Hclock Henv]] Houtputs Hrunning Hp Hservice.
 unfold memory_lr_timing_successors,memory_local_timing_successors in Houtputs.
 pose proof (@memory_terminal_same p (fst a) (state,core) Hg) as Hterminal.
 rewrite Hrunning in Hterminal.
 cbn [fst snd] in Hterminal,Houtputs.
 setoid_rewrite Hterminal in Houtputs.
 destruct (amemory_prepare _ _ _ _) as [prepareds|reason] eqn:Ha; [|discriminate].
 inversion Houtputs; subst outputs; clear Houtputs.
 destruct (memory_prepared_timing_contains p (fst a) prepareds _ _ _ _ Had Hg Ha Hp)
 as [output [Hin [Hgamma Hlabel]]].
 exists (memory_lr_decorate p theta rho (snd a)
 (memory_timing_annotation p output,collecting_prepared_label (snd output))).
 split.
 - apply in_map_iff. eexists; split; [reflexivity|].
   apply in_map_iff. exists output; split; [reflexivity|exact Hin].
 - unfold memory_lr_timed_gamma,memory_lr_decorate; simpl.
   split; [exact Hgamma|].
   unfold lr_calculated_next; simpl. rewrite Hlabel,<- (memory_pipeline_prepared_service_event _ _ _ _ _ _ Hp).
   eapply lr_service_step_observation; eauto.
Qed.
