(* SPDX-License-Identifier: BSD-3-Clause
   Universal observation progress from deterministic structural preparation.
   Actual clocks may differ. No timing equality or abstract best-transformer
   claim is made, and no producer iteration bound enters this argument. *)
From Stdlib Require Import List Arith Lia QArith.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore CfgRound CfgLocalTiming CfgServiceRealization CfgFetchAddresses
 LocalRoundTiming MachineComparisonCommit.
Import ListNotations.

Theorem cfg_completed_update_structural_unique program parameters delay before
 clock label events after finish otherClock otherLabel otherEvents otherAfter otherFinish :
 cfg_completed_update program parameters delay before clock label events after finish ->
 cfg_completed_update program parameters delay before otherClock otherLabel otherEvents otherAfter otherFinish ->
 label=otherLabel /\ events=otherEvents /\ after=otherAfter.
Proof.
 intros Hfirst Hsecond; inversion Hfirst; inversion Hsecond; subst.
 repeat match goal with Hpair:(_,_) = (_,_) |- _ => inversion Hpair; clear Hpair; subst end.
 match goal with
 | H1:cfg_prepare ?p ?m ?s ?c=RoundCoreSuccess (?n,?prepared),
   H2:cfg_prepare ?p ?m ?s ?c=RoundCoreSuccess (?n2,?prepared2) |- _ =>
   rewrite H1 in H2; inversion H2; subst
 end; auto.
Qed.

Theorem cfg_completed_trace_event_prefix program parameters delay before clock labels events after finish :
 cfg_completed_trace program parameters delay before clock labels events after finish ->
 forall otherClock otherLabels otherEvents otherAfter otherFinish,
 cfg_completed_trace program parameters delay before otherClock otherLabels otherEvents otherAfter otherFinish ->
 (length labels<=length otherLabels)%nat ->
 exists suffix,otherEvents=events++suffix.
Proof.
 intro Hfirst; induction Hfirst; intros otherClock otherLabels otherEvents otherAfter otherFinish Hsecond Hlength.
 - exists otherEvents; reflexivity.
 - inversion Hsecond as [|before2 clock2 label2 events2 middle2 middleClock2 labels2 rest2 after2 finish2 Hupdate2 Htail2]; subst.
   + simpl in Hlength; lia.
   + destruct (cfg_completed_update_structural_unique _ _ _ _ _ _ _ _ _ _ _ _ _ _ H Hupdate2) as [Hlabel [Hevents Hmiddle]].
     subst label2 events2 middle2.
     destruct (IHHfirst _ _ _ _ _ Htail2 ltac:(simpl in Hlength; lia)) as [suffix Hsuffix].
     exists suffix; rewrite Hsuffix,app_assoc; reflexivity.
Qed.

Theorem cfg_oldest_retirement_in_every_long_trace program parameters model file entry zero signed unsigned
 delay start departure prefixLabels prefixEvents state core clock index task :
 cfg_supported_source_image program ->
 local_pending_service
 (cfg_emitted_pending program parameters delay
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) start)
 departure delay ->
 cfg_completed_trace program parameters delay
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry)
 start prefixLabels prefixEvents (state,core) clock ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 comparison_retirement_oldest task (round_core_slots core)=true ->
 exists rounds pc cache,forall otherClock labels events after finish,
 cfg_completed_trace program parameters delay (state,core) otherClock labels events after finish ->
 (rounds<=length labels)%nat ->
 In (RoundRetireObservation (round_core_task_occurrence task) pc cache) events.
Proof.
 intros Himage Hservice Hprefix Hslot Hold.
 destruct (cfg_initialized_oldest_timed_retirement _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Himage Hservice Hprefix Hslot Hold)
 as [retiredState [retiredClock [retirementLabels [retirementEvents [pc [cache [Htrace [Hevent Hcharge]]]]]]]].
 exists (length retirementLabels),pc,cache.
 intros otherClock labels events after finish Hother Hlength.
 destruct (cfg_completed_trace_event_prefix _ _ _ _ _ _ _ _ _ Htrace _ _ _ _ _ Hother Hlength) as [suffix ->].
 apply in_app_iff; left; exact Hevent.
Qed.

Definition cfg_retirement_free occurrence events := forall pc cache,
 ~In (RoundRetireObservation occurrence pc cache) events.
Corollary cfg_no_unbounded_oldest_retirement_free_traces program parameters model file entry zero signed unsigned
 delay start departure prefixLabels prefixEvents state core clock index task :
 cfg_supported_source_image program ->
 local_pending_service
 (cfg_emitted_pending program parameters delay
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) start)
 departure delay ->
 cfg_completed_trace program parameters delay
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry)
 start prefixLabels prefixEvents (state,core) clock ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 comparison_retirement_oldest task (round_core_slots core)=true ->
 ~(forall rounds,exists labels events after finish,
 cfg_completed_trace program parameters delay (state,core) clock labels events after finish /\
 length labels=rounds /\ cfg_retirement_free (round_core_task_occurrence task) events).
Proof.
 intros Himage Hservice Hprefix Hslot Hold Havoid.
 destruct (cfg_oldest_retirement_in_every_long_trace _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Himage Hservice Hprefix Hslot Hold)
 as [rounds [pc [cache Hall]]].
 destruct (Havoid rounds) as [labels [events [after [finish [Htrace [Hlength Hfree]]]]]].
 apply (Hfree pc cache); eapply Hall; [exact Htrace|lia].
Qed.
