(* SPDX-License-Identifier: BSD-3-Clause
   Typed LR component checker and maximal-execution soundness composition.
   LR parameters are independent inputs, never selected by certificate data.
   Source admission/initial containment and resource laws remain explicit. *)
From Stdlib Require Import List Bool ZArith QArith Relation_Operators.
From WcetProof Require Import RegisterIdentity Invariant Flow FlowArray
 AssemblyValueSemantics AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderInvariant
 AssemblyOrderPotential AssemblyOrderTermination AssemblyOrderProgress
 AssemblyMemoryCFG AssemblyMemoryPotential AssemblyMemoryProgress
 MachineRoundCore CfgRound CfgLocalClosure CfgCheckedInvariant CfgFetchAddresses CfgTaskAdmission
 CfgMaximalExecution CfgBoundComposition MemoryPipelineRound MemoryPipelineClosure
 MemoryPipelineInvariant MemoryPipelineAdmission MemoryPipelineFetch MemoryPipelineMaximal MemoryPipelineBound
 LRSemantics MachineLRPaths MachineLRInfinite LRLabelCharges CfgLRFlow
 CfgLRMaximal CfgLRTerminalBound CfgLRNoInfinite.
Import ListNotations.
Local Open Scope Q_scope.
Definition lr_parameters_validb theta rho amount :=
 Qle_bool 0 theta && negb(Qle_bool rho 0) && Qle_bool 0 amount.
Lemma lr_parameters_validb_sound theta rho amount :
 lr_parameters_validb theta rho amount=true -> 0<=theta /\ 0<rho /\ 0<=amount.
Proof.
 unfold lr_parameters_validb; rewrite !andb_true_iff.
 intros [[Ht Hr] Ha]; apply Qle_bool_iff in Ht,Ha.
 apply negb_true_iff in Hr. split; [exact Ht|]. split; [|exact Ha].
 destruct (Qlt_le_dec 0 rho); [assumption|].
 apply Qle_bool_iff in q; rewrite q in Hr; discriminate.
Qed.

Definition cfg_lr_bound_components_check p evidence theta rho g witness project dimensions
 initial rows sites terms offsets upper ranks cap :=
 lr_parameters_validb theta rho (round_core_model_request_size (cfg_local_model p)) &&
 cfg_bound_components_check p evidence
 (lr_label_delay theta rho (round_core_model_request_size (cfg_local_model p)))
 g witness project dimensions initial rows sites terms offsets upper ranks cap.

Definition memory_lr_bound_components_check p evidence theta rho g witness project dimensions
 valueEvidence sites terms offsets upper ranks cap :=
 lr_parameters_validb theta rho (round_core_model_request_size (memory_local_model p)) &&
 memory_bound_components_check p evidence
 (lr_label_delay theta rho (round_core_model_request_size (memory_local_model p)))
 g witness project dimensions valueEvidence sites terms offsets upper ranks cap.

Theorem cfg_lr_checked_finite_maximal_bound p evidence theta rho g witness project dimensions
 file entry zero signed unsigned delivered departure initial rows sites terms offsets upper ranks cap
 labels events after finish :
 let beginning := (OrderState (LoopState entry file zero) signed unsigned,
 machine_round_initial (cfg_local_model p) file entry) in
 cfg_lr_bound_components_check p evidence theta rho g witness project dimensions
 initial rows sites terms offsets upper ranks cap=true ->
 cfg_supported_source_image (cfg_local_program p) ->
 machine_path_resource (cfg_prepare (cfg_local_program p) (cfg_local_model p))
 theta rho (fst beginning) (snd beginning)
 (round_core_model_request_size (cfg_local_model p)) delivered departure ->
 order_gamma initial (fst beginning) -> cfg_normalized_gamma (cfg_local_entry p) beginning ->
 cfg_lr_observed_trace p theta rho beginning (lr_service_initial theta) labels events after finish ->
 cfg_lr_finite_maximal p theta rho after finish ->
 cfg_finished_at (cfg_local_program p) (cfg_local_exit p) after /\ lr_service_clock finish<=flow_claimed witness.
Proof.
 cbn zeta; intros Hcheck Hsupported Hresource Hv Hg Htrace Hmaximal.
 unfold cfg_lr_bound_components_check in Hcheck; apply andb_true_iff in Hcheck as [Hparameters Hcheck].
 destruct (lr_parameters_validb_sound _ _ _ Hparameters) as [Ht [Hr Hsize]].
 destruct (cfg_bound_components_checked _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcheck)
 as [Hi [Hb [Hcount [Hcaps Hlp]]]].
 assert (Hvalue:order_check (cfg_local_program p) (cfg_local_exit p) initial rows=true).
 { unfold order_total_check in Hcount; apply andb_true_iff in Hcount as [Hpotential _].
   eapply order_checked_values; exact Hpotential. }
 assert (Hfinished:cfg_finished_at (cfg_local_program p) (cfg_local_exit p) after).
 { exact (cfg_lr_finite_maximal_is_exit p theta rho (cfg_local_model p)
 file entry zero signed unsigned initial rows delivered departure labels events after finish
 Ht Hr Hsupported Hvalue Hv Hresource Htrace Hmaximal). }
 split; [exact Hfinished|].
 eapply (cfg_lr_terminal_bound_indexed p evidence theta rho g witness project dimensions
 (cfg_local_model p) file entry zero signed unsigned initial rows sites terms offsets upper ranks cap);
 try eassumption; [apply rt_refl|apply cfg_finished_is_concrete_terminal; exact Hfinished].
Qed.

Theorem memory_lr_checked_finite_maximal_bound p evidence theta rho g witness project dimensions
 file entry zero signed unsigned memory delivered departure valueEvidence sites terms offsets upper ranks cap
 labels events after finish :
 let beginning := ((OrderState (LoopState entry file zero) signed unsigned,memory),
 machine_round_initial (memory_local_model p) file entry) in
 memory_lr_bound_components_check p evidence theta rho g witness project dimensions
 valueEvidence sites terms offsets upper ranks cap=true ->
 memory_supported_source_image (memory_local_program p) ->
 machine_path_resource (memory_pipeline_prepare (memory_local_program p) (memory_local_model p))
 theta rho (fst beginning) (snd beginning)
 (round_core_model_request_size (memory_local_model p)) delivered departure ->
 memory_cfg_gamma (memory_cfg_entry (memory_local_program p)) (fst beginning) ->
 memory_normalized_gamma (memory_local_entry p) beginning ->
 memory_lr_observed_trace p theta rho beginning (lr_service_initial theta) labels events after finish ->
 memory_lr_finite_maximal p theta rho after finish ->
 memory_finished_at (memory_local_program p) after /\ lr_service_clock finish<=flow_claimed witness.
Proof.
 cbn zeta; intros Hcheck Hsupported Hresource Hv Hg Htrace Hmaximal.
 unfold memory_lr_bound_components_check in Hcheck; apply andb_true_iff in Hcheck as [Hparameters Hcheck].
 destruct (lr_parameters_validb_sound _ _ _ Hparameters) as [Ht [Hr Hsize]].
 destruct (memory_bound_components_checked _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcheck)
 as [He [Hi [Hb [Hcount [Hcaps Hlp]]]]].
 assert (Hvalue:check_invariant (memory_cfg_ops (memory_local_program p)) tt valueEvidence=true).
 { unfold memory_total_check,memory_potential_check in Hcount; rewrite !andb_true_iff in Hcount; tauto. }
 assert (Hfinished:memory_finished_at (memory_local_program p) after).
 { exact (memory_lr_finite_maximal_is_exit p theta rho (memory_local_model p)
 file entry zero signed unsigned memory valueEvidence delivered departure labels events after finish
 Ht Hr Hsupported Hvalue Hv Hresource Htrace Hmaximal). }
 split; [exact Hfinished|].
 eapply (memory_lr_terminal_bound_indexed p evidence theta rho g witness project dimensions
 (memory_local_model p) file entry zero signed unsigned memory valueEvidence sites terms offsets upper ranks cap);
 try eassumption; [apply rt_refl|apply memory_finished_is_concrete_terminal; assumption].
Qed.

Theorem cfg_lr_checked_no_infinite p evidence theta rho g witness project dimensions
 file entry zero signed unsigned states services initial rows sites terms offsets upper ranks cap :
 cfg_lr_bound_components_check p evidence theta rho g witness project dimensions
 initial rows sites terms offsets upper ranks cap=true ->
 states 0%nat=(OrderState (LoopState entry file zero) signed unsigned,machine_round_initial (cfg_local_model p) file entry) ->
 order_gamma initial (fst(states 0%nat)) ->
 ~machine_lr_infinite_execution (cfg_prepare (cfg_local_program p) (cfg_local_model p))
 (fun state=>cfg_local_program p (order_pc state)<>None) theta rho states services.
Proof.
 intros Hcheck Hinitial Hv.
 unfold cfg_lr_bound_components_check in Hcheck; apply andb_true_iff in Hcheck as [_ Hcheck].
 destruct (cfg_bound_components_checked _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcheck)
 as [_ [_ [Hcount _]]].
 eapply (cfg_lr_no_infinite p theta rho (cfg_local_model p) file entry zero signed unsigned
 initial rows sites terms offsets upper ranks cap states services); try eassumption.
 rewrite Hinitial; apply rt_refl.
Qed.
Theorem memory_lr_checked_no_infinite p evidence theta rho g witness project dimensions
 file entry zero signed unsigned memory states services valueEvidence sites terms offsets upper ranks cap :
 memory_lr_bound_components_check p evidence theta rho g witness project dimensions
 valueEvidence sites terms offsets upper ranks cap=true ->
 states 0%nat=((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial (memory_local_model p) file entry) ->
 memory_cfg_gamma (memory_cfg_entry (memory_local_program p)) (fst(states 0%nat)) ->
 ~machine_lr_infinite_execution (memory_pipeline_prepare (memory_local_program p) (memory_local_model p))
 (fun state=>memory_cfg_image (memory_local_program p) (order_pc(fst state))<>None) theta rho states services.
Proof.
 intros Hcheck Hinitial Hv.
 unfold memory_lr_bound_components_check in Hcheck; apply andb_true_iff in Hcheck as [_ Hcheck].
 destruct (memory_bound_components_checked _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcheck)
 as [_ [_ [_ [Hcount _]]]].
 eapply (memory_lr_no_infinite p theta rho (memory_local_model p) file entry zero signed unsigned memory
 valueEvidence sites terms offsets upper ranks cap states services); try eassumption.
 rewrite Hinitial; apply rt_refl.
Qed.
