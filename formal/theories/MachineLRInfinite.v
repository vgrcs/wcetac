(* SPDX-License-Identifier: BSD-3-Clause
   Infinite executions yield arbitrarily long finite observed prefixes.
   A separately established round capacity excludes them. *)
From Stdlib Require Import List QArith Lia.
From WcetProof Require Import MachineRoundCore MachineServiceEvents LRSemantics
 MachineLRObserved CollectingTimedRound LocalRoundTiming.
Import ListNotations.
Section Infinite.
Context {Architecture:Type}.
Variable prepare:Architecture -> machine_round_core ->
 machine_round_result (Architecture*machine_round_prepared).
Variable present:Architecture -> Prop.
Variables theta rho:Q.
Definition machine_lr_infinite_execution
 (states:nat->Architecture*machine_round_core) (services:nat->lr_service_state) :=
 forall n,present (fst(states n)) /\ exists prepared,
 prepare (fst(states n)) (snd(states n))=RoundCoreSuccess(fst(states(S n)),prepared) /\
 snd(states(S n))=machine_round_prepared_after prepared /\
 lr_service_step theta rho (machine_service_event prepared) (services n) (services(S n)).

Lemma machine_lr_observed_append before service labels events middle midservice rest more after finish :
 machine_lr_observed_trace prepare present theta rho before service labels events middle midservice ->
 machine_lr_observed_trace prepare present theta rho middle midservice rest more after finish ->
 machine_lr_observed_trace prepare present theta rho before service (labels++rest) (events++more) after finish.
Proof.
 intros Hfirst Hsecond; induction Hfirst; simpl; [exact Hsecond|].
 rewrite <-app_assoc; econstructor; eauto.
Qed.
Theorem machine_lr_infinite_prefix states services :
 machine_lr_infinite_execution states services ->
 forall n,exists labels events,
 machine_lr_observed_trace prepare present theta rho (states 0%nat) (services 0%nat)
 labels events (states n) (services n) /\ length labels=n.
Proof.
 intros Hrun n; induction n.
 - exists [],[]; split; [constructor|reflexivity].
 - destruct IHn as [labels [events [Hprefix Hlength]]].
   destruct (Hrun n) as [Hpresent [prepared [Hp [Hafter Hservice]]]].
   exists (labels++[machine_local_prepared_label prepared]),
    (events++machine_round_prepared_events prepared).
   split; [|rewrite length_app,Hlength; simpl; lia].
   eapply machine_lr_observed_append; [exact Hprefix|].
   destruct (states n) as [state core] eqn:Hs, (states(S n)) as [next after] eqn:Ht.
   simpl in *; subst after.
   rewrite <-(app_nil_r (machine_round_prepared_events prepared)).
   econstructor; [exact Hpresent|exact Hp|exact Hservice|constructor].
Qed.
End Infinite.
