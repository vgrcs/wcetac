(* SPDX-License-Identifier: BSD-3-Clause
   Realize finite paths of unchanged executable preparations. No proposed
   departure or completed timing schedule is an input to path realization. *)
From Stdlib Require Import List QArith Relation_Operators.
From WcetProof Require Import MachineRoundCore LRPendingEvents LRSemantics
 MachineServiceEvents MachineLRExecution MachineLRRealization.
Import ListNotations.
Local Open Scope Q_scope.
Section Paths.
Context {Architecture:Type}.
Variable prepare : Architecture -> machine_round_core ->
 machine_round_result (Architecture * machine_round_prepared).
Variables theta rho:Q.
Definition machine_prepared_step (before after:Architecture*machine_round_core) :=
 exists prepared,
 prepare (fst before) (snd before)=RoundCoreSuccess(fst after,prepared) /\
 snd after=machine_round_prepared_after prepared.

Lemma machine_lr_trace_append state core service requests events middle midcore midservice
 rest more final last finish :
 machine_lr_trace prepare theta rho state core service requests events middle midcore midservice ->
 machine_lr_trace prepare theta rho middle midcore midservice rest more final last finish ->
 machine_lr_trace prepare theta rho state core service (requests++rest) (events++more) final last finish.
Proof.
 intros Hfirst Hsecond; induction Hfirst; simpl; [exact Hsecond|].
 rewrite <-app_assoc; econstructor; eauto.
Qed.

Lemma machine_lr_idle_realized state core service next prepared :
 prepare state core=RoundCoreSuccess(next,prepared) ->
 machine_service_request (lr_service_clock service) prepared=None ->
 machine_lr_trace prepare theta rho state core service [] [machine_service_event prepared]
 next (machine_round_prepared_after prepared)
 {|lr_service_clock:=lr_service_clock service+1;lr_service_block:=lr_service_block service|}.
Proof.
 intros Hp Hr.
 assert (He:machine_service_event prepared=LRServiceIdle).
 { unfold machine_service_request in Hr; unfold machine_service_event.
   destruct (machine_round_prepared_request prepared); [discriminate|reflexivity]. }
 replace ([]:list lr_pending_request) with
 (emitted_requests (lr_service_clock service) prepared++[])
 by (unfold emitted_requests; rewrite Hr; reflexivity).
 econstructor; [exact Hp|rewrite He; constructor|constructor].
Qed.

Variables initial:Architecture.
Variable initialcore:machine_round_core.
Hypothesis fetch_completion : forall requests events state core service next prepared request,
 machine_lr_trace prepare theta rho initial initialcore (lr_service_initial theta)
 requests events state core service ->
 prepare state core=RoundCoreSuccess(next,prepared) ->
 machine_service_request (lr_service_clock service) prepared=Some request ->
 exists finish,
 machine_lr_trace prepare theta rho state core service [request] [machine_service_event prepared]
 next (machine_round_prepared_after prepared) finish.

Theorem machine_prepared_path_realize before after :
 clos_refl_trans _ machine_prepared_step before after ->
 forall service prefix events,
 machine_lr_trace prepare theta rho initial initialcore (lr_service_initial theta)
 prefix events (fst before) (snd before) service ->
 exists requests more finish,
 machine_lr_trace prepare theta rho (fst before) (snd before) service
 requests more (fst after) (snd after) finish.
Proof.
 intro Hpath; induction Hpath; intros service prefix events Hprefix.
 - destruct x as [state core],y as [next after]; simpl in *.
   destruct H as [prepared [Hp Hafter]]; simpl in *; subst after.
   destruct (machine_service_request (lr_service_clock service) prepared) as [request|] eqn:Hr.
   + destruct (fetch_completion _ _ _ _ _ _ _ _ Hprefix Hp Hr) as [finish Hstep].
     exists [request],[machine_service_event prepared],finish; exact Hstep.
   + eexists [],[machine_service_event prepared],_; eapply machine_lr_idle_realized; eauto.
 - exists [],[],service; constructor.
 - destruct (IHHpath1 _ _ _ Hprefix) as [requests [more [middle Hfirst]]].
   pose proof (machine_lr_trace_append _ _ _ _ _ _ _ _ _ _ _ _ _ Hprefix Hfirst) as Hextended.
   destruct (IHHpath2 _ _ _ Hextended) as [rest [extra [finish Hsecond]]].
   exists (requests++rest),(more++extra),finish.
   eapply machine_lr_trace_append; eauto.
Qed.
End Paths.

From WcetProof Require Import LRGlobalAccounting MachineLRRequestSizes
 CfgRound CfgFreshness MemoryPipelineRound MemoryPipelineOperands.

(* Resource assumptions apply to requests emitted by the program at their
   actual arrival. They contain no supplied finish bound or execution. *)
Record machine_path_resource {Architecture:Type}
 (prepare:Architecture -> machine_round_core -> machine_round_result (Architecture*machine_round_prepared))
 theta rho initial initialcore amount delivered departure : Prop := {
 path_resource_accounting : indexed_global_accounting (fun _=>amount) delivered;
 path_resource_fifo : indexed_global_fifo (fun _=>amount) delivered;
 path_resource_pending : forall requests events state core service next prepared request,
 machine_lr_trace prepare theta rho initial initialcore (lr_service_initial theta)
 requests events state core service ->
 prepare state core=RoundCoreSuccess(next,prepared) ->
 machine_service_request (lr_service_clock service) prepared=Some request ->
 machine_owner_pending_service theta rho requests service request delivered /\
 (forall time,delivered (lr_pending_id request) time == amount ->
 exists finish,departure (lr_pending_id request) finish /\ finish<=time) /\
 (forall first second,departure (lr_pending_id request) first ->
 departure (lr_pending_id request) second -> first==second) /\
 (forall finish,departure (lr_pending_id request) finish -> lr_service_clock service<=finish)
}.

Theorem cfg_lr_prepared_path_realize program parameters theta rho initial initialcore delivered departure after :
 0<=theta -> 0<rho ->
 machine_path_resource (cfg_prepare program parameters) theta rho initial initialcore
 (round_core_model_request_size parameters) delivered departure ->
 clos_refl_trans _ (cfg_successful_step program parameters) (initial,initialcore) after ->
 exists requests events finish,
 cfg_lr_trace program parameters theta rho initial initialcore (lr_service_initial theta)
 requests events (fst after) (snd after) finish.
Proof.
 intros Ht Hr [Ha Hfifo Hresource] Hpath.
 assert (Hcomplete: forall requests events state core service next prepared request,
 machine_lr_trace (cfg_prepare program parameters) theta rho initial initialcore (lr_service_initial theta)
 requests events state core service ->
 cfg_prepare program parameters state core=RoundCoreSuccess(next,prepared) ->
 machine_service_request (lr_service_clock service) prepared=Some request ->
 exists finish,machine_lr_trace (cfg_prepare program parameters) theta rho state core service
 [request] [machine_service_event prepared] next (machine_round_prepared_after prepared) finish).
 { intros requests events state core service next prepared request Hprefix Hp Hrequest.
   destruct (Hresource _ _ _ _ _ _ _ _ Hprefix Hp Hrequest) as [Hs [Hd [Hu Hc]]].
   destruct (cfg_lr_next_fetch_realized _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
   Ht Hr Hprefix Hp Hrequest Ha Hfifo Hs Hd Hu Hc) as [finish [Hdep [Hb Hstep]]].
   eexists; exact Hstep. }
 exact (machine_prepared_path_realize (cfg_prepare program parameters) theta rho initial initialcore
 Hcomplete (initial,initialcore) after Hpath (lr_service_initial theta) [] [] (MachineLRNil _ _ _ _ _ _)).
Qed.

Theorem memory_lr_prepared_path_realize program parameters theta rho initial initialcore delivered departure after :
 0<=theta -> 0<rho ->
 machine_path_resource (memory_pipeline_prepare program parameters) theta rho initial initialcore
 (round_core_model_request_size parameters) delivered departure ->
 clos_refl_trans _ (memory_successful_step program parameters) (initial,initialcore) after ->
 exists requests events finish,
 memory_lr_trace program parameters theta rho initial initialcore (lr_service_initial theta)
 requests events (fst after) (snd after) finish.
Proof.
 intros Ht Hr [Ha Hfifo Hresource] Hpath.
 assert (Hcomplete: forall requests events state core service next prepared request,
 machine_lr_trace (memory_pipeline_prepare program parameters) theta rho initial initialcore (lr_service_initial theta)
 requests events state core service ->
 memory_pipeline_prepare program parameters state core=RoundCoreSuccess(next,prepared) ->
 machine_service_request (lr_service_clock service) prepared=Some request ->
 exists finish,machine_lr_trace (memory_pipeline_prepare program parameters) theta rho state core service
 [request] [machine_service_event prepared] next (machine_round_prepared_after prepared) finish).
 { intros requests events state core service next prepared request Hprefix Hp Hrequest.
   destruct (Hresource _ _ _ _ _ _ _ _ Hprefix Hp Hrequest) as [Hs [Hd [Hu Hc]]].
   destruct (memory_lr_next_fetch_realized _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
   Ht Hr Hprefix Hp Hrequest Ha Hfifo Hs Hd Hu Hc) as [finish [Hdep [Hb Hstep]]].
   eexists; exact Hstep. }
 exact (machine_prepared_path_realize (memory_pipeline_prepare program parameters) theta rho initial initialcore
 Hcomplete (initial,initialcore) after Hpath (lr_service_initial theta) [] [] (MachineLRNil _ _ _ _ _ _)).
Qed.
