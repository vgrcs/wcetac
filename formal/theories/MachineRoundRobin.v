(* SPDX-License-Identifier: BSD-3-Clause
   Concrete coupling of executable machine rounds to the continuing RR
   resource. Fetch arrivals are the actual round clock; requests are not
   supplied by a producer. No arbiter enters the analysis or checker. *)
From Stdlib Require Import List Arith Sorting.Permutation QArith Lia Lqa.
From WcetProof Require Import MachineRoundCore MachineServiceEvents MachineLRObserved
 MachineLRInfinite CollectingTimedRound LocalRoundTiming LRPendingEvents LRService
 LRSemantics RoundRobinResource RoundRobinMachineService.
Import ListNotations.
Local Open Scope Q_scope.
Definition machine_rr_requested prepared :=
 match machine_round_prepared_request prepared with Some _=>true|None=>false end.
Definition machine_rr_size units prepared :=
 forall request,machine_round_prepared_request prepared=Some request -> lr_pending_size request=rr_qnat units.
Lemma machine_rr_event units prepared :
 machine_rr_size units prepared -> machine_service_event prepared=
 if machine_rr_requested prepared then LRServiceRequest(rr_qnat units) else LRServiceIdle.
Proof.
 intros H; unfold machine_service_event,machine_rr_requested.
 destruct (machine_round_prepared_request prepared) eqn:E; [rewrite (H _ E)|]; reflexivity.
Qed.
Definition machine_rr_corresponds population resource service :=
 lr_service_clock service==rr_qnat(rr_machine_now resource) /\
 rr_qnat(rr_machine_last resource)<=lr_service_envelope (rr_machine_theta population) (rr_machine_rho population) service /\
 lr_service_work_nonnegative service /\ Permutation population (rr_machine_order resource).
Lemma machine_rr_initial_corresponds population :
 machine_rr_corresponds population (rr_machine_initial population) (lr_service_initial(rr_machine_theta population)).
Proof.
 split; [reflexivity|]. split.
 - pose proof (proj2 (lr_service_initial_observation (rr_machine_theta population) (rr_machine_rho population))); cbn [rr_machine_initial rr_machine_last]; rewrite H; apply Qle_refl.
 - split; [apply lr_service_initial_work_nonnegative|apply Permutation_refl].
Qed.
Section Machine.
Context {Architecture:Type}.
Variable prepare:Architecture -> machine_round_core -> machine_round_result (Architecture*machine_round_prepared).
Variable present:Architecture -> Prop.
Variable units:nat.
Variable others:nat -> nat -> bool.
Variable target:nat.
Inductive machine_rr_trace :
 (Architecture*machine_round_core) -> rr_machine_clock -> list local_round_label -> list machine_round_observation ->
 (Architecture*machine_round_core) -> rr_machine_clock -> Prop :=
| MachineRRNil state resource : machine_rr_trace state resource [] [] state resource
| MachineRRSnoc beginning initial labels events state core resource next prepared following :
 machine_rr_trace beginning initial labels events (state,core) resource ->
 present state -> prepare state core=RoundCoreSuccess(next,prepared) ->
 rr_machine_service units others target (machine_rr_requested prepared) resource following ->
 machine_rr_trace beginning initial (labels++[machine_local_prepared_label prepared])
 (events++machine_round_prepared_events prepared) (next,machine_round_prepared_after prepared) following.

Theorem machine_rr_trace_projects population beginning initial labels events state resource :
 (0<units)%nat -> NoDup population -> In target population ->
 (forall state core next prepared,prepare state core=RoundCoreSuccess(next,prepared) -> machine_rr_size units prepared) ->
 machine_rr_trace beginning initial labels events state resource ->
 forall service,machine_rr_corresponds population initial service ->
 exists finish,
 machine_lr_observed_trace prepare present (rr_machine_theta population) (rr_machine_rho population)
 beginning service labels events state finish /\ machine_rr_corresponds population resource finish.
Proof.
 intros Hu Hnd Hin Hsizes Htrace; induction Htrace; intros service Hstart.
 - exists service; split; [constructor|assumption].
 - destruct (IHHtrace service Hstart) as [middle [Hprefix [Hclock [Henvelope [Hwork Hpop]]]]].
   destruct (rr_machine_service_embeds units others target population _ _ _ middle
    Hu Hnd Hin Hpop Hclock Henvelope Hwork H1) as [finish [Hstep Hrelation]].
   exists finish; split; [|exact Hrelation].
   eapply machine_lr_observed_append; [exact Hprefix|].
   rewrite <-(app_nil_r(machine_round_prepared_events prepared)).
   econstructor; [exact H|exact H0| |constructor].
   rewrite (machine_rr_event units prepared (Hsizes _ _ _ _ H0)); exact Hstep.
Qed.

Theorem machine_rr_prepared_progress population state core resource next prepared :
 NoDup population -> In target population -> Permutation population (rr_machine_order resource) ->
 present state -> prepare state core=RoundCoreSuccess(next,prepared) ->
 exists more after following,machine_rr_trace (state,core) resource
 [machine_local_prepared_label prepared] more after following.
Proof.
 intros Hnd Hin Hpop Hp Hprepare.
 destruct (rr_machine_service_total units others target (machine_rr_requested prepared) resource
 (Permutation_NoDup Hpop Hnd) (Permutation_in target Hpop Hin)) as [following Hstep].
 exists (machine_round_prepared_events prepared),(next,machine_round_prepared_after prepared),following.
 change ([machine_local_prepared_label prepared]) with ([]++[machine_local_prepared_label prepared]).
 change (machine_round_prepared_events prepared) with ([]++machine_round_prepared_events prepared).
 econstructor; eauto; constructor.
Qed.
Definition machine_rr_infinite (states:nat->Architecture*machine_round_core) (resources:nat->rr_machine_clock) :=
 forall n,present(fst(states n)) /\ exists prepared,
 prepare (fst(states n)) (snd(states n))=RoundCoreSuccess(fst(states(S n)),prepared) /\
 snd(states(S n))=machine_round_prepared_after prepared /\
 rr_machine_service units others target (machine_rr_requested prepared) (resources n) (resources(S n)).
Theorem machine_rr_infinite_prefix states resources :
 machine_rr_infinite states resources -> forall n,exists labels events,
 machine_rr_trace (states 0%nat) (resources 0%nat) labels events (states n) (resources n) /\ length labels=n.
Proof.
 intros H n; induction n.
 - exists [],[]; split; [constructor|reflexivity].
 - destruct IHn as [labels [events [Hprefix Hlength]]].
   destruct (H n) as [Hp [prepared [Hprepare [Hafter Hstep]]]].
   exists (labels++[machine_local_prepared_label prepared]),(events++machine_round_prepared_events prepared).
   split; [|rewrite length_app,Hlength; simpl; lia].
   destruct (states n) as [state core] eqn:Hs,(states(S n)) as [next after] eqn:Ht; simpl in *; subst after.
   econstructor; eauto.
Qed.
End Machine.
Print Assumptions machine_rr_trace_projects.
Print Assumptions machine_rr_prepared_progress.
Print Assumptions machine_rr_infinite_prefix.
