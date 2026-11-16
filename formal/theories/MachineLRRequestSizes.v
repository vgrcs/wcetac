(* SPDX-License-Identifier: BSD-3-Clause
   Fetch request sizes are derived from executable preparation, not evidence.
   Data accesses retain the existing memory semantics. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore ComparisonRound CfgRound MemoryPipelineRound MachineComparisonCommit
 LRPendingEvents LRSemantics MachineServiceEvents MachineLRExecution.
Import ListNotations.
Local Open Scope Q_scope.
Lemma cfg_assemble_request_size program model state core next retiring retired selected published prepared request :
 cfg_assemble program model state core next retiring retired selected=RoundCoreSuccess (published,prepared) ->
 machine_round_prepared_request prepared=Some request -> lr_pending_size request=round_core_model_request_size model.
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
Theorem cfg_prepare_request_size program parameters state core next prepared request :
 cfg_prepare program parameters state core=RoundCoreSuccess (next,prepared) ->
 machine_round_prepared_request prepared=Some request -> lr_pending_size request=round_core_model_request_size parameters.
Proof.
 unfold cfg_prepare.
 destruct (match cfg_selected_control program state core with
 | None=>true | Some selected=>match nth_error (machine_round_slot_list (round_core_slots core)) selected with
   | Some (RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core) | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[published retired]|]; try discriminate.
   apply (cfg_assemble_request_size _ (comparison_round_model program parameters)).
 - apply (cfg_assemble_request_size _ (comparison_round_model program parameters)).
Qed.
Lemma memory_pipeline_assemble_request_size program model state core next retiring retired selected published prepared request :
 memory_pipeline_assemble program model state core next retiring retired selected=RoundCoreSuccess (published,prepared) ->
 machine_round_prepared_request prepared=Some request -> lr_pending_size request=round_core_model_request_size model.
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
Theorem memory_pipeline_prepare_request_size program parameters state core next prepared request :
 memory_pipeline_prepare program parameters state core=RoundCoreSuccess (next,prepared) ->
 machine_round_prepared_request prepared=Some request -> lr_pending_size request=round_core_model_request_size parameters.
Proof.
 unfold memory_pipeline_prepare.
 destruct (match cfg_selected_control (memory_pipeline_order_image program) (fst state) core with
 | None=>true | Some selected=>match nth_error (machine_round_slot_list (round_core_slots core)) selected with
   | Some (RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core) | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (memory_pipeline_retirement program (comparison_round_model (memory_pipeline_order_image program) parameters) state core index) as [[published retired]|]; try discriminate.
   apply (memory_pipeline_assemble_request_size _ (comparison_round_model (memory_pipeline_order_image program) parameters)).
 - apply (memory_pipeline_assemble_request_size _ (comparison_round_model (memory_pipeline_order_image program) parameters)).
Qed.

Section Sizes.
Context {Architecture:Type}.
Variable prepare : Architecture -> machine_round_core ->
 machine_round_result (Architecture * machine_round_prepared).
Variable amount : Q.
Hypothesis prepare_size : forall state core next prepared request,
 prepare state core=RoundCoreSuccess(next,prepared) ->
 machine_round_prepared_request prepared=Some request ->
 lr_pending_size request=amount.
Lemma prepared_service_request_size state core next prepared clock request :
 prepare state core=RoundCoreSuccess(next,prepared) ->
 machine_service_request clock prepared=Some request ->
 lr_pending_size request=amount.
Proof.
 intros Hp. unfold machine_service_request.
 destruct (machine_round_prepared_request prepared) as [raw|] eqn:Hr; try discriminate.
 intro H; inversion H; subst; simpl. eapply prepare_size; eauto.
Qed.
Theorem machine_lr_request_sizes theta rho state core service requests events final last finish :
 machine_lr_trace prepare theta rho state core service requests events final last finish ->
 Forall (fun request => lr_pending_size request=amount) requests.
Proof.
 intro Htrace; induction Htrace; [constructor|].
 apply Forall_app; split; [|exact IHHtrace].
 unfold emitted_requests.
 destruct (machine_service_request (lr_service_clock service) prepared) as [request|] eqn:Hr.
 - constructor; [eapply prepared_service_request_size; eauto|constructor].
 - constructor.
Qed.
End Sizes.

Theorem cfg_lr_request_sizes program parameters theta rho state core service requests events final last finish :
 cfg_lr_trace program parameters theta rho state core service requests events final last finish ->
 Forall (fun request => lr_pending_size request=round_core_model_request_size parameters) requests.
Proof.
 apply machine_lr_request_sizes. intros; eapply cfg_prepare_request_size; eauto.
Qed.
Theorem cfg_lr_extended_sizes program parameters theta rho state core service requests events final last finish next prepared request :
 cfg_lr_trace program parameters theta rho state core service requests events final last finish ->
 cfg_prepare program parameters final last=RoundCoreSuccess(next,prepared) ->
 machine_service_request (lr_service_clock finish) prepared=Some request ->
 forall r, In r (requests++[request]) ->
 round_core_model_request_size parameters=lr_pending_size r.
Proof.
 intros Htrace Hp Hr r Hin. symmetry.
 apply in_app_or in Hin; destruct Hin as [Hin|[Heq|[]]].
 - pose proof (cfg_lr_request_sizes _ _ _ _ _ _ _ _ _ _ _ _ Htrace) as Hsizes.
   rewrite Forall_forall in Hsizes. apply Hsizes; exact Hin.
 - subst r. eapply prepared_service_request_size; [|exact Hp|exact Hr].
   intros; eapply cfg_prepare_request_size; eauto.
Qed.

Theorem memory_lr_request_sizes program parameters theta rho state core service requests events final last finish :
 memory_lr_trace program parameters theta rho state core service requests events final last finish ->
 Forall (fun request => lr_pending_size request=round_core_model_request_size parameters) requests.
Proof.
 apply machine_lr_request_sizes. intros; eapply memory_pipeline_prepare_request_size; eauto.
Qed.
Theorem memory_lr_extended_sizes program parameters theta rho state core service requests events final last finish next prepared request :
 memory_lr_trace program parameters theta rho state core service requests events final last finish ->
 memory_pipeline_prepare program parameters final last=RoundCoreSuccess(next,prepared) ->
 machine_service_request (lr_service_clock finish) prepared=Some request ->
 forall r, In r (requests++[request]) ->
 round_core_model_request_size parameters=lr_pending_size r.
Proof.
 intros Htrace Hp Hr r Hin. symmetry.
 apply in_app_or in Hin; destruct Hin as [Hin|[Heq|[]]].
 - pose proof (memory_lr_request_sizes _ _ _ _ _ _ _ _ _ _ _ _ Htrace) as Hsizes.
   rewrite Forall_forall in Hsizes. apply Hsizes; exact Hin.
 - subst r. eapply prepared_service_request_size; [|exact Hp|exact Hr].
   intros; eapply memory_pipeline_prepare_request_size; eauto.
Qed.
