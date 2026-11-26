(* SPDX-License-Identifier: BSD-3-Clause
   Finite existence by retirement allowance, not by choosing an infinite run. *)
From Stdlib Require Import List QArith Lia.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 AssemblyOrderValues AssemblyOrderTermination MachineRoundCore LocalRoundTiming
 CfgLocalTiming CfgServiceRealization CfgFetchAddresses CfgEmptyProgress
 CfgObservationAccounting CfgProgressAccounting CfgMaximalExecution.
Import ListNotations.

Lemma cfg_completed_terminal_running_prefix program parameters delay before clock labels events after finish :
 cfg_completed_trace program parameters delay before clock labels events after finish ->
 program (order_pc (fst after))=None ->
 exists ls es last time,
 cfg_running_trace program parameters delay before clock ls es last time /\
 program (order_pc (fst last))=None.
Proof.
 intros Htrace; induction Htrace; intro Hterminal.
 - exists [],[],state,clock; split; [constructor|exact Hterminal].
 - destruct (program (order_pc (fst before))) eqn:Hsource.
   + destruct (IHHtrace Hterminal) as [ls [es [last [time [Hrun Hend]]]]].
     exists (label::ls),(events++es),last,time; split; [|exact Hend].
     econstructor; [split; [congruence|exact H]|exact Hrun].
   + exists [],[],before,clock; split; [constructor|exact Hsource].
Qed.

Theorem cfg_initialized_finite_terminal program parameters model file entry zero signed unsigned
 delay start departure exit initial rows sites terms offsets upper ranks cap :
 let beginning := (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) in
 cfg_supported_source_image program ->
 local_pending_service (cfg_emitted_pending program parameters delay beginning start) departure delay ->
 order_total_check program exit initial rows sites terms offsets upper ranks cap=true ->
 order_gamma initial (fst beginning) ->
 exists labels events after finish,
 cfg_running_trace program parameters delay beginning start labels events after finish /\
 cfg_finite_maximal program parameters delay after finish.
Proof.
 cbn zeta; intros Himage Hservice Hcheck Hvalue.
 set (beginning := (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry)) in *.
 set (budget := Z.to_nat ((cap+1)*upper+cap)).
 assert (Hbounded:forall labels events after finish,
   cfg_completed_trace program parameters delay beginning start labels events after finish ->
   (cfg_retirement_count events<=budget)%nat).
 { intros; eapply cfg_checked_progress_bounds_retirement_observations; eauto. }
 assert (Hfinish:forall remaining labels events state clock,
   cfg_completed_trace program parameters delay beginning start labels events state clock ->
   (budget<=cfg_retirement_count events+remaining)%nat ->
   exists ls es last time,
   cfg_completed_trace program parameters delay beginning start ls es last time /\
   program (order_pc (fst last))=None).
 { intro remaining; induction remaining as [|remaining IH]; intros labels events [state core] clock Hprefix Hallow;
   destruct (program (order_pc state)) as [instruction|] eqn:Hsource.
   - destruct (cfg_initialized_nonterminal_retirement _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Himage Hservice Hprefix Hsource)
       as [after [finish [ls [es [Hmore Hpositive]]]]].
     pose proof (cfg_completed_trace_append _ _ _ _ _ _ _ _ _ _ _ _ _ Hprefix Hmore) as Hextended.
     pose proof (Hbounded _ _ _ _ Hextended).
     rewrite cfg_retirement_count_app in H; lia.
   - exists labels,events,(state,core),clock; auto.
   - destruct (cfg_initialized_nonterminal_retirement _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Himage Hservice Hprefix Hsource)
       as [after [finish [ls [es [Hmore Hpositive]]]]].
     eapply IH; [eapply cfg_completed_trace_append; eauto|].
     rewrite cfg_retirement_count_app; lia.
   - exists labels,events,(state,core),clock; auto. }
 destruct (Hfinish budget [] [] beginning start (CfgCompletedTraceNil _ _ _ _ _) ltac:(simpl; lia))
   as [ls [es [last [time [Htrace Hterminal]]]]].
 destruct (cfg_completed_terminal_running_prefix _ _ _ _ _ _ _ _ _ Htrace Hterminal)
   as [labels [events [after [finish [Hrun Hend]]]]].
 exists labels,events,after,finish; split; [exact Hrun|].
 intros [label [more [next [nextClock [Hpresent Hstep]]]]]; exact (Hpresent Hend).
Qed.
