(* SPDX-License-Identifier: BSD-3-Clause
   A derived round-count bound from retirement progress. No traversal budget
   enters the pipeline transformer, and this is not a cycle-cost assignment. *)
From Stdlib Require Import List Arith Lia Relation_Operators.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore CfgRound CfgFreshness CfgLocalTiming CfgObservationAccounting CfgRetirementDistance.
Import ListNotations.
Local Open Scope nat_scope.
Lemma cfg_running_trace_split program parameters delay before clock labels events after finish n :
 cfg_running_trace program parameters delay before clock labels events after finish ->
 n<=length labels ->
 exists firstLabels firstEvents middle middleClock restLabels restEvents,
 cfg_running_trace program parameters delay before clock firstLabels firstEvents middle middleClock /\
 cfg_running_trace program parameters delay middle middleClock restLabels restEvents after finish /\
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

Theorem cfg_round_count_from_retirements program parameters model file entry zero signed unsigned delay n :
 forall before clock labels events after finish,
 clos_refl_trans _ (cfg_successful_step program parameters)
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) before ->
 cfg_running_trace program parameters delay before clock labels events after finish ->
 length labels<=n -> length labels<=5*cfg_retirement_count events+4.
Proof.
 induction n as [|n IH]; intros before clock labels events after finish Hrun Htrace Hlength.
 - lia.
 - destruct (Nat.le_gt_cases (length labels) 4) as [Hshort|Hlong]; [lia|].
   destruct (cfg_running_trace_split _ _ _ _ _ _ _ _ _ 5 Htrace ltac:(lia))
    as [front [observed [middle [middleClock [tail [remaining [Hfront [Htail [Hlen [Hlabels Hevents]]]]]]]]]].
   assert (Hpositive:0<cfg_retirement_count observed).
   { destruct (Nat.eq_dec (cfg_retirement_count observed) 0) as [Hz|Hnz]; [|lia].
     destruct before as [state core].
     assert (Hpresent:program (order_pc state)<>None).
     { inversion Hfront; subst; [simpl in Hlen; lia|exact (proj1 H)]. }
     destruct (program (order_pc state)) as [instruction|] eqn:Hsource; [|contradiction].
     pose proof (cfg_nonterminal_retirement_free_distance program parameters model file entry zero signed unsigned delay
      state core clock front observed middle middleClock instruction Hrun Hsource
      (cfg_running_trace_completed _ _ _ _ _ _ _ _ _ Hfront) Hz); lia. }
   assert (Hmiddle:clos_refl_trans _ (cfg_successful_step program parameters)
    (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) middle).
   { eapply rt_trans; [exact Hrun|]. apply cfg_completed_trace_erases with (delay:=delay) (clock:=clock)
     (labels:=front) (events:=observed) (finish:=middleClock).
     eapply cfg_running_trace_completed; exact Hfront. }
   assert (HtailLength:length tail<=n) by (rewrite Hlabels,app_length in Hlength; lia).
   pose proof (IH _ _ _ _ _ _ Hmiddle Htail HtailLength) as Hbound.
   rewrite Hlabels,app_length,Hevents,cfg_retirement_count_app; lia.
Qed.
