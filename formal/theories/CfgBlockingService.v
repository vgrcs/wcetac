(* SPDX-License-Identifier: BSD-3-Clause
   Operational blocking fetch transactions in CFG rounds. Retiming preserves
   all machine states and observations; only the external clock changes. *)
From Stdlib Require Import QArith Qminmax Lqa List.
From WcetProof Require Import LocalBlockingService LocalRoundTiming CfgLocalTiming
 CfgRound CfgServiceRealization CollectingTimedRound MachineRoundCore LRPendingEvents.
Import ListNotations.
Local Open Scope Q_scope.

Definition blocking_round_finish delay clock label :=
 match label with
 | LocalCacheMiss=>Qmax (clock+1) (clock+delay)
 | _=>clock+1
 end.
Definition cfg_blocking_transaction delay core prepared clock finish :=
 match machine_local_prepared_label prepared with
 | LocalCacheMiss => exists request departure,
   machine_round_prepared_request prepared=Some request /\
   lr_pending_id request=round_core_next_request core /\
   blocking_completion delay (lr_pending_id request) clock departure /\
   finish=Qmax (clock+1) departure
 | _=> finish=clock+1
 end.
Definition cfg_blocking_update program parameters delay before clock label events after finish :=
 cfg_running_update program parameters delay before clock label events after finish /\
 exists next prepared,
 cfg_prepare program parameters (fst before) (snd before)=RoundCoreSuccess (next,prepared) /\
 after=(next,machine_round_prepared_after prepared) /\
 cfg_blocking_transaction delay (snd before) prepared clock finish.

Lemma blocking_round_step delay clock label :
 0<=delay -> local_round_step delay clock label (blocking_round_finish delay clock label).
Proof. intro Hd; destruct label; simpl; constructor; lra. Qed.

Lemma cfg_preparation_blocking_transaction program parameters delay state core next prepared clock :
 0<=delay -> cfg_prepare program parameters state core=RoundCoreSuccess (next,prepared) ->
 cfg_blocking_transaction delay core prepared clock
 (blocking_round_finish delay clock (machine_local_prepared_label prepared)).
Proof.
 intros Hd Hp. unfold cfg_blocking_transaction.
 destruct (machine_local_prepared_label prepared) eqn:Hl; simpl; try reflexivity.
 destruct (cfg_miss_has_request _ Hl) as [request Hr].
 destruct (blocking_completion_exists delay (lr_pending_id request) clock Hd) as [finish Hfinish].
 pose proof (blocking_completion_exact _ _ _ _ Hfinish); subst finish.
 exists request,(clock+delay); repeat split; auto.
 eapply cfg_prepare_request_identity; eauto.
Qed.

Theorem cfg_blocking_update_retime program parameters delay before oldClock label events after oldFinish clock :
 0<=delay -> cfg_running_update program parameters delay before oldClock label events after oldFinish ->
 cfg_blocking_update program parameters delay before clock label events after
 (blocking_round_finish delay clock label).
Proof.
 intros Hd [Hpresent Hupdate]. inversion Hupdate; subst.
 split.
 - split; [exact Hpresent|]. econstructor; [eassumption|apply blocking_round_step; exact Hd].
 - do 2 eexists; split; [eassumption|]. split; [reflexivity|].
   eapply cfg_preparation_blocking_transaction; eauto.
Qed.

Inductive cfg_blocking_trace program parameters delay :
 (AssemblyOrderSemantics.order_state * machine_round_core) -> Q ->
 list local_round_label -> list machine_round_observation ->
 (AssemblyOrderSemantics.order_state * machine_round_core) -> Q -> Prop :=
| CfgBlockingNil state clock : cfg_blocking_trace program parameters delay state clock [] [] state clock
| CfgBlockingCons before clock label events middle middleClock labels rest after finish :
 cfg_blocking_update program parameters delay before clock label events middle middleClock ->
 cfg_blocking_trace program parameters delay middle middleClock labels rest after finish ->
 cfg_blocking_trace program parameters delay before clock (label::labels) (events++rest) after finish.

Theorem cfg_blocking_trace_sound program parameters delay before clock labels events after finish :
 cfg_blocking_trace program parameters delay before clock labels events after finish ->
 cfg_running_trace program parameters delay before clock labels events after finish.
Proof. intro H; induction H; [constructor|]. econstructor; [exact (proj1 H)|exact IHcfg_blocking_trace]. Qed.
Theorem cfg_running_trace_blocking_retime program parameters delay before oldClock labels events after oldFinish :
 0<=delay -> cfg_running_trace program parameters delay before oldClock labels events after oldFinish ->
 forall clock,exists finish,cfg_blocking_trace program parameters delay before clock labels events after finish.
Proof.
 intros Hd Htrace. induction Htrace; intro clock'.
 - exists clock'; constructor.
 - destruct (IHHtrace (blocking_round_finish delay clock' label)) as [finish' Hrest].
   exists finish'. econstructor; [eapply cfg_blocking_update_retime; eauto|exact Hrest].
Qed.

(* The transaction releases the only queue slot before the next round. The
   remaining round interval is idle time, not an overlapping service request. *)
Theorem cfg_blocking_transaction_releases delay core prepared clock finish :
 cfg_blocking_transaction delay core prepared clock finish ->
 machine_local_prepared_label prepared=LocalCacheMiss ->
 exists request departure,
 blocking_completion delay request clock departure /\ departure<=finish.
Proof.
 unfold cfg_blocking_transaction. intros H Hl; rewrite Hl in H.
 destruct H as [request [departure [Hr [Hi [Hc Hf]]]]]; subst finish.
 exists (lr_pending_id request),departure; split; [exact Hc|apply Q.le_max_r].
Qed.

Theorem cfg_blocking_transaction_resource delay core prepared clock finish :
 cfg_blocking_transaction delay core prepared clock finish ->
 blocking_evolution delay (BlockingIdle clock) (BlockingIdle finish).
Proof.
 unfold cfg_blocking_transaction.
 destruct (machine_local_prepared_label prepared); intro H.
 - subst finish. eapply BlockingEvolutionWait with (later:=clock+1); [lra|constructor].
 - subst finish. eapply BlockingEvolutionWait with (later:=clock+1); [lra|constructor].
 -
 destruct H as [request [departure [Hr [Hi [Hc Hfinish]]]]]; subst finish.
 eapply blocking_evolution_append; [eapply blocking_completion_evolution; exact Hc|].
 eapply BlockingEvolutionWait; [apply Q.le_max_r|constructor].
Qed.
Theorem cfg_blocking_trace_resource program parameters delay before clock labels events after finish :
 cfg_blocking_trace program parameters delay before clock labels events after finish ->
 blocking_evolution delay (BlockingIdle clock) (BlockingIdle finish).
Proof.
 intro H; induction H; [constructor|].
 destruct H as [_ [next [prepared [Hp [Ha Htransaction]]]]].
 eapply blocking_evolution_append; [eapply cfg_blocking_transaction_resource; exact Htransaction|exact IHcfg_blocking_trace].
Qed.
