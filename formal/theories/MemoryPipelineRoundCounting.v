(* SPDX-License-Identifier: BSD-3-Clause
   A derived round-count bound from retirement progress. No traversal budget
   enters the pipeline transformer, and this is not a cycle-cost assignment. *)
From Stdlib Require Import List Arith Lia Relation_Operators.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore CfgRound CfgFreshness CfgLocalTiming CfgObservationAccounting CfgRetirementDistance AssemblyMemoryCFG MemoryPipelineRound MemoryPipelineOperands MemoryPipelineTiming MemoryPipelineRetirementDistance.
Import ListNotations.
Local Open Scope nat_scope.
Lemma memory_running_trace_split program parameters delay before clock labels events after finish n :
 memory_running_trace program parameters delay before clock labels events after finish ->
 n<=length labels ->
 exists firstLabels firstEvents middle middleClock restLabels restEvents,
 memory_running_trace program parameters delay before clock firstLabels firstEvents middle middleClock /\
 memory_running_trace program parameters delay middle middleClock restLabels restEvents after finish /\
 length firstLabels=n /\ labels=firstLabels++restLabels /\ events=firstEvents++restEvents.
Proof.
 intro Htrace; revert n; induction Htrace; intros n Hlength.
 - destruct n; [|simpl in Hlength; lia].
   exists [],[],state,clock,[],[]; repeat split; constructor.
 - destruct n as [|n].
   + exists [],[],before,clock,(label::labels),(events++rest); split; [constructor|].
     split; [econstructor; eauto|auto].
   + destruct (IHHtrace n ltac:(simpl in Hlength; lia))
     as [front [observed [cut [cutClock [tail [remaining [Hfront [Htail [Hlen [Hlabels Hevents]]]]]]]]]].
     exists (label::front),(events++observed),cut,cutClock,tail,remaining.
     split; [econstructor; eauto|]. split; [exact Htail|]. split; [simpl; lia|].
     split; [simpl; now rewrite Hlabels|rewrite Hevents,app_assoc; reflexivity].
Qed.

Theorem memory_round_count_from_retirements program parameters model file entry zero signed unsigned memory delay n :
 forall before clock labels events after finish,
 clos_refl_trans _ (memory_successful_step program parameters)
 ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry) before ->
 memory_running_trace program parameters delay before clock labels events after finish ->
 length labels<=n -> length labels<=5*cfg_retirement_count events+4.
Proof.
 induction n as [|n IH]; intros before clock labels events after finish Hrun Htrace Hlength.
 - lia.
 - destruct (Nat.le_gt_cases (length labels) 4) as [Hshort|Hlong]; [lia|].
   destruct (memory_running_trace_split _ _ _ _ _ _ _ _ _ 5 Htrace ltac:(lia))
    as [front [observed [middle [middleClock [tail [remaining [Hfront [Htail [Hlen [Hlabels Hevents]]]]]]]]]].
   assert (Hpositive:0<cfg_retirement_count observed).
   { destruct (Nat.eq_dec (cfg_retirement_count observed) 0) as [Hz|Hnz]; [|lia].
     destruct before as [state core].
     assert (Hpresent:memory_cfg_image program (order_pc (fst state))<>None).
     { inversion Hfront; subst; [simpl in Hlen; lia|exact (proj1 H)]. }
     destruct (memory_cfg_image program (order_pc (fst state))) as [instruction|] eqn:Hsource; [|contradiction].
     pose proof (memory_nonterminal_retirement_free_distance program parameters model file entry zero signed unsigned memory delay
      state core clock front observed middle middleClock instruction Hrun Hsource
      (memory_running_trace_completed _ _ _ _ _ _ _ _ _ Hfront) Hz); lia. }
   assert (Hmiddle:clos_refl_trans _ (memory_successful_step program parameters)
    ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry) middle).
   { eapply rt_trans; [exact Hrun|]. apply memory_completed_trace_erases with (delay:=delay) (clock:=clock)
     (labels:=front) (events:=observed) (finish:=middleClock).
     eapply memory_running_trace_completed; exact Hfront. }
   assert (HtailLength:length tail<=n) by (rewrite Hlabels,length_app in Hlength; lia).
   pose proof (IH _ _ _ _ _ _ Hmiddle Htail HtailLength) as Hbound.
   rewrite Hlabels,length_app,Hevents,cfg_retirement_count_app; lia.
Qed.

From Stdlib Require Import ZArith.
From WcetProof Require Import AssemblyMemoryProgress MemoryPipelineCount.
(* The multiplier counts a proved maximum gap between retirements. Elapsed
   charges remain determined by the actual round labels and service delay. *)
Theorem memory_checked_total_bounds_rounds p parameters model file entry zero signed unsigned memory delay
 evidence sites terms offsets upper ranks cap clock labels events after finish :
 memory_total_check p evidence sites terms offsets upper ranks cap=true ->
 memory_cfg_gamma (memory_cfg_entry p) (OrderState (LoopState entry file zero) signed unsigned,memory) ->
 memory_running_trace p parameters delay
 ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry)
 clock labels events after finish ->
 (length labels<=5*Z.to_nat((cap+1)*upper+cap)+4)%nat.
Proof.
 intros Hcheck Hinitial Htrace.
 pose proof (memory_checked_total_bounds_retirements p parameters delay evidence sites terms offsets upper ranks cap
 ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry)
 clock labels events after finish Hcheck Hinitial
 (memory_running_trace_completed _ _ _ _ _ _ _ _ _ Htrace)) as Hcount.
 pose proof (memory_round_count_from_retirements p parameters model file entry zero signed unsigned memory delay
 (length labels) _ _ _ _ _ _ (rt_refl _ _ _) Htrace (Nat.le_refl _)) as Hrounds.
 lia.
Qed.

From Stdlib Require Import QArith.
From WcetProof Require Import LocalRoundTiming CfgInfiniteExecution.
Section InfiniteMemoryRun.
Variables (p:memory_cfg_problem) (parameters:machine_round_model) (delay:Q).
Variable states : nat -> (memory_cfg_state * machine_round_core).
Variable clocks : nat -> Q.
Variable labels : nat -> local_round_label.
Variable events : nat -> list machine_round_observation.
Hypothesis updates : forall n,memory_running_update p parameters delay
 (states n) (clocks n) (labels n) (events n) (states (S n)) (clocks (S n)).
Lemma memory_running_segment rounds : forall start,
 memory_running_trace p parameters delay (states start) (clocks start)
 (cfg_run_labels labels start rounds) (cfg_run_events events start rounds)
 (states (start+rounds)%nat) (clocks (start+rounds)%nat).
Proof.
 induction rounds; intro start; simpl.
 - rewrite Nat.add_0_r; constructor.
 - replace (start+S rounds)%nat with (S start+rounds)%nat by lia.
   econstructor; [apply updates|apply IHrounds].
Qed.
Theorem memory_checked_no_infinite_running_trace model file entry zero signed unsigned memory
 evidence sites terms offsets upper ranks cap :
 states 0%nat=((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry) ->
 memory_total_check p evidence sites terms offsets upper ranks cap=true ->
 memory_cfg_gamma (memory_cfg_entry p) (fst (states 0%nat)) -> False.
Proof.
 intros Hinitial Hcheck Hvalue.
 pose proof (memory_running_segment (S (5*Z.to_nat((cap+1)*upper+cap)+4)) 0%nat) as Hprefix.
 rewrite Hinitial in Hprefix,Hvalue.
 pose proof (memory_checked_total_bounds_rounds p parameters model file entry zero signed unsigned memory delay
 evidence sites terms offsets upper ranks cap _ _ _ _ _ Hcheck Hvalue Hprefix) as Hbound.
 rewrite cfg_run_labels_length in Hbound; lia.
Qed.
End InfiniteMemoryRun.

From WcetProof Require Import CfgRoundCapacity.
Theorem memory_checked_round_capacity p parameters model file entry zero signed unsigned memory delay
 evidence sites terms offsets upper ranks cap before clock labels events after finish :
 memory_total_check p evidence sites terms offsets upper ranks cap=true ->
 memory_cfg_gamma (memory_cfg_entry p) (fst before) ->
 clos_refl_trans _ (memory_successful_step p parameters)
 ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry) before ->
 memory_running_trace p parameters delay before clock labels events after finish ->
 (length labels<=cfg_total_round_capacity upper cap)%nat.
Proof.
 intros Hcheck Hinitial Hrun Htrace.
 pose proof (memory_round_count_from_retirements p parameters model file entry zero signed unsigned memory delay
 (length labels) before clock labels events after finish Hrun Htrace (Nat.le_refl _)) as Hrounds.
 pose proof (memory_checked_total_bounds_retirements _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcheck Hinitial
 (memory_running_trace_completed _ _ _ _ _ _ _ _ _ Htrace)) as Hcount.
 unfold cfg_total_round_capacity; lia.
Qed.
