(* SPDX-License-Identifier: BSD-3-Clause
   Exact adapter for the existing local contract. No LR or scheduler premise. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import ServiceInterfaces ServiceTiming LocalRoundTiming.
Import ListNotations.
Local Open Scope Q_scope.
Set Implicit Arguments.

Definition local_service_timing : service_timing Q Q local_round_label :=
 {| timing_admitted := fun delay => 0 <= delay;
    timing_step := local_round_step;
    timing_clock := fun clock => clock;
    timing_charge := fun delay _ label _ => local_round_charge delay label |}.
Theorem local_service_timing_laws : service_timing_laws local_service_timing.
Proof. constructor; intros; eapply local_round_charge_sound; eauto. Qed.
Theorem local_service_step_exact delay before label after :
 timing_step local_service_timing delay before label after <->
 local_round_step delay before label after.
Proof. reflexivity. Qed.
Theorem local_service_trace_adapter delay before labels after :
 local_round_trace delay before labels after ->
 service_timed_trace local_service_timing delay before (local_round_charge_sum delay labels) after.
Proof.
 intro H; induction H; simpl; [constructor|].
 exact (@ServiceTraceCons Q Q local_round_label local_service_timing delay before label middle (local_round_charge_sum delay labels) after H IHlocal_round_trace).
Qed.
Theorem local_service_trace_reflection delay before charged after :
 service_timed_trace local_service_timing delay before charged after ->
 exists labels, local_round_trace delay before labels after /\
 charged = local_round_charge_sum delay labels.
Proof.
 intro H; induction H.
 - exists []; split; [constructor|reflexivity].
 - destruct IHservice_timed_trace as [labels [Ht Hc]].
   exists (e::labels); split; [econstructor; eauto|simpl; now subst rest].
Qed.
Section Pending.
Context {Request:Type}.
Variable pending : Request -> Q -> Prop.
Variable departure : Request -> Q -> Q -> Prop.
Variable delay : Q.
Definition local_service_context := (Request * Q)%type.
Definition local_service_pending : pending_service_interface local_service_context Q :=
 {| pending_service_contract := fun c => local_pending_service pending departure delay /\ pending (fst c) (snd c);
    pending_service_deadline := fun c => snd c + delay;
    pending_service_completed := fun c finish => departure (fst c) (snd c) finish /\ snd c <= finish;
    pending_service_completion_time := fun finish => finish |}.
Theorem local_service_pending_laws : pending_service_laws local_service_pending.
Proof.
 constructor; intros [request arrival] [Hs Hp]; simpl in *.
 destruct (@local_pending_service_completion Request pending departure delay request arrival Hs Hp) as [finish [Hd [Ha Hb]]].
 exists finish; repeat split; assumption.
Qed.
End Pending.
Print Assumptions local_service_timing_laws.
Print Assumptions local_service_trace_adapter.
Print Assumptions local_service_trace_reflection.
Print Assumptions local_service_pending_laws.
