(* SPDX-License-Identifier: BSD-3-Clause
   LR decoration of the existing collecting CFG transfer. Both cache cases
   retain their whole configurations; elapsed cost never selects a successor.
   Clock/envelope containment concerns endpoints, not each actual response. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import AssemblyOrderSemantics MachineRoundCore CfgRound
 CollectingRound CollectingFinite CollectingTimedRound LocalRoundTiming
 CfgCollecting CfgLocalClosure CfgCheckedInvariant CfgTimingCoverage
 MachineServiceEvents MachineLRRequestSizes LRSemantics LRCalculatedTiming.
Import ListNotations.
Local Open Scope Q_scope.

Definition cfg_lr_label_event amount label :=
 match label with LocalCacheMiss=>LRServiceRequest amount | _=>LRServiceIdle end.

Lemma cfg_prepared_service_event program parameters state core next prepared :
 cfg_prepare program parameters state core=RoundCoreSuccess(next,prepared) ->
 machine_service_event prepared=
 cfg_lr_label_event (round_core_model_request_size parameters) (machine_local_prepared_label prepared).
Proof.
 intro Hp. unfold machine_service_event,machine_local_prepared_label,collecting_timing_label.
 destruct (machine_round_prepared_request prepared) as [request|] eqn:Hr; simpl.
 - rewrite (cfg_prepare_request_size _ _ _ _ _ _ _ Hp Hr); reflexivity.
 - destruct (collecting_observes_fetch (machine_round_prepared_events prepared)); reflexivity.
Qed.

Definition cfg_lr_timed_annotation := (cfg_annotation*(Q*Q))%type.
Definition cfg_lr_timed_gamma theta rho (a:cfg_lr_timed_annotation)
 (s:(order_state*machine_round_core)*lr_service_state) :=
 cfg_normalized_gamma (fst a) (fst s) /\
 lr_service_clock (snd s)<=fst(snd a) /\
 lr_service_envelope theta rho (snd s)<=snd(snd a).

Definition cfg_lr_decorate p theta rho clocks output : cfg_lr_timed_annotation :=
 (fst output,lr_calculated_next (theta,rho) clocks
 (cfg_lr_label_event (round_core_model_request_size (cfg_local_model p)) (snd output))).

Definition cfg_lr_timing_successors p theta rho (a:cfg_lr_timed_annotation) :=
 option_map (map (cfg_lr_decorate p theta rho (snd a)))
 (cfg_local_timing_successors p (fst a)).

Theorem cfg_lr_timing_successors_contains p theta rho a outputs state core service next prepared finish :
 0<=theta -> 0<rho ->
 cfg_lr_timed_gamma theta rho a ((state,core),service) ->
 cfg_lr_timing_successors p theta rho a=Some outputs ->
 cfg_concrete_terminal p (state,core)=false ->
 cfg_prepare (cfg_local_program p) (cfg_local_model p) state core=RoundCoreSuccess(next,prepared) ->
 lr_service_step theta rho (machine_service_event prepared) service finish ->
 exists output, In output outputs /\
 cfg_lr_timed_gamma theta rho output ((next,machine_round_prepared_after prepared),finish).
Proof.
 intros Ht Hr [Hg [Hclock Henv]] Houtputs Hrunning Hp Hservice.
 unfold cfg_lr_timing_successors,cfg_local_timing_successors in Houtputs.
 rewrite (@cfg_terminal_same p (fst a) (state,core) Hg),Hrunning in Houtputs.
 destruct (acfg_prepare _ _ _ _) as [prepareds|reason] eqn:Ha; [|discriminate].
 inversion Houtputs; subst outputs; clear Houtputs.
 destruct (cfg_prepared_timing_contains p (fst a) prepareds _ _ _ _ Hg Ha Hp)
 as [output [Hin [Hgamma Hlabel]]].
 exists (cfg_lr_decorate p theta rho (snd a)
 (cfg_timing_annotation p output,collecting_prepared_label (snd output))).
 split.
 - apply in_map_iff. eexists; split; [reflexivity|].
   apply in_map_iff. exists output; split; [reflexivity|exact Hin].
 - unfold cfg_lr_timed_gamma,cfg_lr_decorate; simpl.
   split; [exact Hgamma|].
   unfold lr_calculated_next; simpl. rewrite Hlabel,<- (cfg_prepared_service_event _ _ _ _ _ _ Hp).
   eapply lr_service_step_observation; eauto.
Qed.
