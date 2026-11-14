(* SPDX-License-Identifier: BSD-3-Clause
   Pending membership comes from emitted requests after completed prefixes.
   The inherited request record supplies identity only: the local profile's
   arrival is the external clock, not the unused legacy service clock. *)
From Stdlib Require Import List QArith Relation_Operators.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore ComparisonRound CfgRound CfgLocalTiming CfgFreshness
 CollectingTimedRound LocalRoundTiming LRPendingEvents.
Import ListNotations.
Local Open Scope Q_scope.

Lemma cfg_assemble_request_identity program model state core next retiring retired selected published prepared request :
 cfg_assemble program model state core next retiring retired selected=RoundCoreSuccess (published,prepared) ->
 machine_round_prepared_request prepared=Some request -> lr_pending_id request=round_core_next_request core.
Proof.
 unfold cfg_assemble.
 destruct (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>comparison_round_issue program model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end) as [issue|reason]; try discriminate.
 destruct (cfg_slot program model state core retiring retired 0 (round_core_slot0 (round_core_slots core))); try discriminate.
 destruct (cfg_slot program model state core retiring retired 1 (round_core_slot1 (round_core_slots core))); try discriminate.
 destruct (cfg_slot program model state core retiring retired 2 (round_core_slot2 (round_core_slots core))); try discriminate.
 intro H; inversion H; subst published prepared.
 rewrite (proj1 (proj2 (cfg_control_finish_keeps_observations _ _ _ _))).
 cbn [machine_round_publish_preparation machine_round_prepared_request].
 destruct (machine_round_issue_occurrence issue); [destruct (machine_round_issue_hit issue)|]; try discriminate.
 intro Hrequest; inversion Hrequest; reflexivity.
Qed.
Theorem cfg_prepare_request_identity program parameters state core next prepared request :
 cfg_prepare program parameters state core=RoundCoreSuccess (next,prepared) ->
 machine_round_prepared_request prepared=Some request -> lr_pending_id request=round_core_next_request core.
Proof.
 unfold cfg_prepare.
 destruct (match cfg_selected_control program state core with
 | None=>true | Some selected=>match nth_error (machine_round_slot_list (round_core_slots core)) selected with
   | Some (RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core) | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[published retired]|]; try discriminate.
   apply cfg_assemble_request_identity.
 - apply cfg_assemble_request_identity.
Qed.
Lemma cfg_miss_has_request prepared :
 machine_local_prepared_label prepared=LocalCacheMiss ->
 exists request,machine_round_prepared_request prepared=Some request.
Proof.
 unfold machine_local_prepared_label,collecting_timing_label.
 destruct (machine_round_prepared_request prepared) as [request|] eqn:Hrequest; [eauto|].
 destruct (collecting_observes_fetch (machine_round_prepared_events prepared)); discriminate.
Qed.

Definition cfg_emitted_pending program parameters delay initial start request arrival :=
 exists before labels events next prepared emitted,
 cfg_completed_trace program parameters delay initial start labels events before arrival /\
 cfg_prepare program parameters (fst before) (snd before)=RoundCoreSuccess (next,prepared) /\
 machine_round_prepared_request prepared=Some emitted /\ lr_pending_id emitted=request.

Theorem cfg_reachable_update_completes program parameters delay initial start state core clock labels events next prepared departure :
 local_pending_service (cfg_emitted_pending program parameters delay initial start) departure delay ->
 cfg_completed_trace program parameters delay initial start labels events (state,core) clock ->
 cfg_prepare program parameters state core=RoundCoreSuccess (next,prepared) ->
 exists finish,cfg_completed_update program parameters delay (state,core) clock
 (machine_local_prepared_label prepared) (machine_round_prepared_events prepared)
 (next,machine_round_prepared_after prepared) finish.
Proof.
 intros Hservice Hprefix Hprepare.
 eapply cfg_pending_update_completion; [exact Hservice|exact Hprepare|].
 intro Hmiss; destruct (cfg_miss_has_request _ Hmiss) as [request Hrequest].
 exists (state,core),labels,events,next,prepared,request.
 repeat split; auto. eapply cfg_prepare_request_identity; eauto.
Qed.

Lemma cfg_completed_trace_append program parameters delay before clock labels events middle middleClock rest more after finish :
 cfg_completed_trace program parameters delay before clock labels events middle middleClock ->
 cfg_completed_trace program parameters delay middle middleClock rest more after finish ->
 cfg_completed_trace program parameters delay before clock (labels++rest) (events++more) after finish.
Proof.
 intros Hfirst Hsecond; induction Hfirst; simpl; [exact Hsecond|].
 rewrite <- app_assoc; econstructor; eauto.
Qed.
Theorem cfg_prepared_path_realize program parameters delay initial start departure before after :
 local_pending_service (cfg_emitted_pending program parameters delay initial start) departure delay ->
 clos_refl_trans _ (cfg_successful_step program parameters) before after ->
 forall clock prefixLabels prefixEvents,
 cfg_completed_trace program parameters delay initial start prefixLabels prefixEvents before clock ->
 exists labels events finish,cfg_completed_trace program parameters delay before clock labels events after finish.
Proof.
 intros Hservice Hpath; induction Hpath; intros clock prefixLabels prefixEvents Hprefix.
 - destruct x as [state core],y as [next after]. destruct H as [prepared [Hprepare Hafter]]; simpl in *; subst after.
   destruct (cfg_reachable_update_completes _ _ _ _ _ _ _ _ _ _ _ _ _ Hservice Hprefix Hprepare) as [finish Hupdate].
   exists [machine_local_prepared_label prepared],(machine_round_prepared_events prepared),finish.
   rewrite <- (app_nil_r (machine_round_prepared_events prepared)). econstructor; [exact Hupdate|constructor].
 - exists [],[],clock; constructor.
 - destruct (IHHpath1 _ _ _ Hprefix) as [labels [events [middle Hfirst]]].
   pose proof (cfg_completed_trace_append _ _ _ _ _ _ _ _ _ _ _ _ _ Hprefix Hfirst) as Hextended.
   destruct (IHHpath2 _ _ _ Hextended) as [rest [more [finish Hsecond]]].
   exists (labels++rest),(events++more),finish; eapply cfg_completed_trace_append; eauto.
Qed.

From WcetProof Require Import CfgFetchAddresses CfgRetirementEvents MachineComparisonCommit.
Local Open Scope Q_scope.
Theorem cfg_initialized_oldest_timed_retirement program parameters model file entry zero signed unsigned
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
 exists after finish labels events pc cache,
 cfg_completed_trace program parameters delay (state,core) clock labels events after finish /\
 In (RoundRetireObservation (round_core_task_occurrence task) pc cache) events /\
 finish-clock <= local_round_charge_sum delay labels.
Proof.
 intros Himage Hservice Hprefix Hslot Hold.
 pose proof (cfg_completed_trace_erases _ _ _ _ _ _ _ _ _ Hprefix) as Hrun.
 destruct (cfg_initialized_oldest_eventually_observed _ _ _ _ _ _ _ _ _ _ _ _ Himage Hrun Hslot Hold)
 as [[finalState finalCore] [next [prepared [cache [Hpath [Hprepare [Harch Hevent]]]]]]].
 destruct (cfg_prepared_path_realize _ _ _ _ _ _ _ _ Hservice Hpath _ _ _ Hprefix)
 as [labels [events [middle Htimed]]].
 pose proof (cfg_completed_trace_append _ _ _ _ _ _ _ _ _ _ _ _ _ Hprefix Htimed) as Hextended.
 destruct (cfg_reachable_update_completes _ _ _ _ _ _ _ _ _ _ _ _ _ Hservice Hextended Hprepare) as [finish Hupdate].
 assert (Hlast:cfg_completed_trace program parameters delay (finalState,finalCore) middle
 [machine_local_prepared_label prepared] (machine_round_prepared_events prepared)
 (next,machine_round_prepared_after prepared) finish).
 { rewrite <- (app_nil_r (machine_round_prepared_events prepared)); econstructor; [exact Hupdate|constructor]. }
 pose proof (cfg_completed_trace_append _ _ _ _ _ _ _ _ _ _ _ _ _ Htimed Hlast) as Hwhole.
 exists (next,machine_round_prepared_after prepared),finish,
 (labels++[machine_local_prepared_label prepared]),(events++machine_round_prepared_events prepared),(order_pc next),cache.
 split; [exact Hwhole|]. split.
 - apply in_app_iff; right; exact Hevent.
 - eapply cfg_completed_trace_charge; exact Hwhole.
Qed.
