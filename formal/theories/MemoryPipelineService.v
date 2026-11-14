(* SPDX-License-Identifier: BSD-3-Clause
   Pending membership comes from emitted requests after completed prefixes.
   The inherited request record supplies identity only: the local profile's
   arrival is the external clock, not the unused legacy service clock. *)
From Stdlib Require Import List QArith Relation_Operators.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore ComparisonRound CfgRound
 CollectingTimedRound LocalRoundTiming LRPendingEvents MemoryPipelineRound MemoryPipelineOperands MemoryPipelineTiming.
Import ListNotations.
Local Open Scope Q_scope.

Lemma memory_pipeline_assemble_request_identity program model state core next retiring retired selected published prepared request :
 memory_pipeline_assemble program model state core next retiring retired selected=RoundCoreSuccess (published,prepared) ->
 machine_round_prepared_request prepared=Some request -> lr_pending_id request=round_core_next_request core.
Proof.
 unfold memory_pipeline_assemble.
 destruct (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>memory_pipeline_issue program model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end) as [issue|reason]; try discriminate.
 destruct (memory_pipeline_slot program model (fst state) core retiring retired 0 (round_core_slot0 (round_core_slots core))); try discriminate.
 destruct (memory_pipeline_slot program model (fst state) core retiring retired 1 (round_core_slot1 (round_core_slots core))); try discriminate.
 destruct (memory_pipeline_slot program model (fst state) core retiring retired 2 (round_core_slot2 (round_core_slots core))); try discriminate.
 intro H; inversion H; subst published prepared.
 rewrite (proj1 (proj2 (cfg_control_finish_keeps_observations _ _ _ _))).
 cbn [machine_round_publish_preparation machine_round_prepared_request].
 destruct (machine_round_issue_occurrence issue); [destruct (machine_round_issue_hit issue)|]; try discriminate.
 intro Hrequest; inversion Hrequest; reflexivity.
Qed.
Theorem memory_pipeline_prepare_request_identity program parameters state core next prepared request :
 memory_pipeline_prepare program parameters state core=RoundCoreSuccess (next,prepared) ->
 machine_round_prepared_request prepared=Some request -> lr_pending_id request=round_core_next_request core.
Proof.
 unfold memory_pipeline_prepare.
 destruct (match cfg_selected_control (memory_pipeline_order_image program) (fst state) core with
 | None=>true | Some selected=>match nth_error (machine_round_slot_list (round_core_slots core)) selected with
   | Some (RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core) | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (memory_pipeline_retirement program (comparison_round_model (memory_pipeline_order_image program) parameters) state core index) as [[published retired]|]; try discriminate.
   apply memory_pipeline_assemble_request_identity.
 - apply memory_pipeline_assemble_request_identity.
Qed.
Lemma memory_miss_has_request prepared :
 machine_local_prepared_label prepared=LocalCacheMiss ->
 exists request,machine_round_prepared_request prepared=Some request.
Proof.
 unfold machine_local_prepared_label,collecting_timing_label.
 destruct (machine_round_prepared_request prepared) as [request|] eqn:Hrequest; [eauto|].
 destruct (collecting_observes_fetch (machine_round_prepared_events prepared)); discriminate.
Qed.

Definition memory_emitted_pending program parameters delay initial start request arrival :=
 exists before labels events next prepared emitted,
 memory_completed_trace program parameters delay initial start labels events before arrival /\
 memory_pipeline_prepare program parameters (fst before) (snd before)=RoundCoreSuccess (next,prepared) /\
 machine_round_prepared_request prepared=Some emitted /\ lr_pending_id emitted=request.

Theorem memory_reachable_update_completes program parameters delay initial start state core clock labels events next prepared departure :
 local_pending_service (memory_emitted_pending program parameters delay initial start) departure delay ->
 memory_completed_trace program parameters delay initial start labels events (state,core) clock ->
 memory_pipeline_prepare program parameters state core=RoundCoreSuccess (next,prepared) ->
 exists finish,memory_completed_update program parameters delay (state,core) clock
 (machine_local_prepared_label prepared) (machine_round_prepared_events prepared)
 (next,machine_round_prepared_after prepared) finish.
Proof.
 intros Hservice Hprefix Hprepare.
 eapply memory_pending_update_completion; [exact Hservice|exact Hprepare|].
 intro Hmiss; destruct (memory_miss_has_request _ Hmiss) as [request Hrequest].
 exists (state,core),labels,events,next,prepared,request.
 repeat split; auto. eapply memory_pipeline_prepare_request_identity; eauto.
Qed.

Lemma memory_completed_trace_append program parameters delay before clock labels events middle middleClock rest more after finish :
 memory_completed_trace program parameters delay before clock labels events middle middleClock ->
 memory_completed_trace program parameters delay middle middleClock rest more after finish ->
 memory_completed_trace program parameters delay before clock (labels++rest) (events++more) after finish.
Proof.
 intros Hfirst Hsecond; induction Hfirst; simpl; [exact Hsecond|].
 rewrite <- app_assoc; econstructor; eauto.
Qed.
Theorem memory_pipeline_prepared_path_realize program parameters delay initial start departure before after :
 local_pending_service (memory_emitted_pending program parameters delay initial start) departure delay ->
 clos_refl_trans _ (memory_successful_step program parameters) before after ->
 forall clock prefixLabels prefixEvents,
 memory_completed_trace program parameters delay initial start prefixLabels prefixEvents before clock ->
 exists labels events finish,memory_completed_trace program parameters delay before clock labels events after finish.
Proof.
 intros Hservice Hpath; induction Hpath; intros clock prefixLabels prefixEvents Hprefix.
 - destruct x as [state core],y as [next after]. destruct H as [prepared [Hprepare Hafter]]; simpl in *; subst after.
   destruct (memory_reachable_update_completes _ _ _ _ _ _ _ _ _ _ _ _ _ Hservice Hprefix Hprepare) as [finish Hupdate].
   exists [machine_local_prepared_label prepared],(machine_round_prepared_events prepared),finish.
   rewrite <- (app_nil_r (machine_round_prepared_events prepared)). econstructor; [exact Hupdate|constructor].
 - exists [],[],clock; constructor.
 - destruct (IHHpath1 _ _ _ Hprefix) as [labels [events [middle Hfirst]]].
   pose proof (memory_completed_trace_append _ _ _ _ _ _ _ _ _ _ _ _ _ Hprefix Hfirst) as Hextended.
   destruct (IHHpath2 _ _ _ Hextended) as [rest [more [finish Hsecond]]].
   exists (labels++rest),(events++more),finish; eapply memory_completed_trace_append; eauto.
Qed.


From WcetProof Require Import AssemblyMemoryCFG MemoryPipelineFetch.
(* A checked address/value transfer and the program admission contract rule out
   a stuck nonterminal round. This is distinct from a bound on how many rounds
   the execution may take. *)
Theorem memory_initialized_nonterminal_successor p parameters model file entry zero signed unsigned memory
 delay start departure labels events state core clock a outputs :
 memory_supported_source_image p ->
 local_pending_service
 (memory_emitted_pending p parameters delay
 ((OrderState(LoopState entry file zero)signed unsigned,memory),machine_round_initial model file entry) start)
 departure delay ->
 memory_completed_trace p parameters delay
 ((OrderState(LoopState entry file zero)signed unsigned,memory),machine_round_initial model file entry)
 start labels events (state,core) clock ->
 memory_cfg_admitted p a=true -> memory_cfg_gamma a state -> memory_cfg_outputs p a=Some outputs ->
 memory_cfg_image p (order_pc(fst state))<>None ->
 exists label more after finish,memory_running_update p parameters delay (state,core) clock label more after finish.
Proof.
 intros Himage Hservice Htrace Had Hg Ho Hsource.
 pose proof(memory_completed_trace_erases _ _ _ _ _ _ _ _ _ Htrace) as Hrun.
 destruct(memory_initialized_update_progress _ _ _ _ _ _ _ _ _ _ _ _ Himage Hrun Had Hg Ho)
 as [next [prepared Hprepare]].
 destruct(memory_reachable_update_completes _ _ _ _ _ _ _ _ _ _ _ _ _ Hservice Htrace Hprepare) as [finish Hupdate].
 do 4 eexists; split; [exact Hsource|exact Hupdate].
Qed.
