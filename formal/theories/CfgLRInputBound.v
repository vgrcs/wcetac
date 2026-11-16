(* SPDX-License-Identifier: BSD-3-Clause
   Independent typed input discharges instruction admission and initialization.
   Resource assumptions describe the selected LR model, not certificate data. *)
From Stdlib Require Import List Bool ZArith QArith.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore
 CollectingFinite AssemblyValueSemantics AssemblyOrderSemantics AssemblyOrderValues
 AssemblyOrderImage AssemblyMemoryCFG WordMemoryFinite Flow
 CfgInputAdmission CfgLocalClosure CfgMaximalExecution
 MemoryPipelineInput MemoryPipelineRound MemoryPipelineClosure MemoryPipelineMaximal
 MachineLRPaths LRSemantics CfgLRFlow CfgLRMaximal CfgLRBound.
Local Open Scope Q_scope.
Definition cfg_lr_input_bound_check code model exit registers entry zero signed unsigned
 evidence theta rho g witness project dimensions initial rows sites terms offsets upper ranks cap :=
 cfg_code_supported code && collecting_finite_registers_admitb registers &&
 cfg_input_count_initial_ok registers entry zero signed unsigned initial &&
 cfg_lr_bound_components_check (cfg_input_problem code model exit registers entry zero signed unsigned)
 evidence theta rho g witness project dimensions initial rows sites terms offsets upper ranks cap.

Theorem cfg_lr_input_maximal_bound code model exit registers entry zero signed unsigned
 evidence theta rho g witness project dimensions initial rows sites terms offsets upper ranks cap
 file actualSigned actualUnsigned delivered departure labels events after finish :
 let problem := cfg_input_problem code model exit registers entry zero signed unsigned in
 let beginning := (OrderState (LoopState entry file zero) actualSigned actualUnsigned,machine_round_initial model file entry) in
 cfg_lr_input_bound_check code model exit registers entry zero signed unsigned
 evidence theta rho g witness project dimensions initial rows sites terms offsets upper ranks cap=true ->
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 machine_path_resource (CfgRound.cfg_prepare (order_code_image code) model)
 theta rho (fst beginning) (snd beginning) (round_core_model_request_size model) delivered departure ->
 cfg_lr_observed_trace problem theta rho beginning (lr_service_initial theta) labels events after finish ->
 cfg_lr_finite_maximal problem theta rho after finish ->
 cfg_finished_at (order_code_image code) exit after /\ lr_service_clock finish<=flow_claimed witness.
Proof.
 cbn zeta; unfold cfg_lr_input_bound_check; rewrite !andb_true_iff.
 intros [[[Hsupport Hregisters] Hinitial] Hcomponents] Hr Hs Hu Hservice Htrace Hmaximal.
 eapply (cfg_lr_checked_finite_maximal_bound (cfg_input_problem code model exit registers entry zero signed unsigned)
 evidence theta rho g witness project dimensions file entry zero actualSigned actualUnsigned delivered departure
 initial rows sites terms offsets upper ranks cap labels events after finish).
 - exact Hcomponents.
 - apply cfg_code_supported_sound; exact Hsupport.
 - exact Hservice.
 - eapply cfg_input_count_initial_contains; eassumption.
 - apply cfg_input_pipeline_contains; assumption.
 - exact Htrace.
 - exact Hmaximal.
Qed.

Definition memory_lr_input_bound_check code model exit registers entry zero signed unsigned cells addressBudget
 evidence theta rho g witness project dimensions valueEvidence sites terms offsets upper ranks cap :=
 memory_code_supported code && collecting_finite_registers_admitb registers &&
 memory_lr_bound_components_check
 (memory_input_problem code model exit registers entry zero signed unsigned cells addressBudget)
 evidence theta rho g witness project dimensions valueEvidence sites terms offsets upper ranks cap.

Theorem memory_lr_input_maximal_bound code model exit registers entry zero signed unsigned cells addressBudget
 evidence theta rho g witness project dimensions valueEvidence sites terms offsets upper ranks cap
 file actualSigned actualUnsigned memory delivered departure labels events after finish :
 let problem := memory_input_problem code model exit registers entry zero signed unsigned cells addressBudget in
 let beginning := ((OrderState (LoopState entry file zero) actualSigned actualUnsigned,memory),machine_round_initial model file entry) in
 memory_lr_input_bound_check code model exit registers entry zero signed unsigned cells addressBudget
 evidence theta rho g witness project dimensions valueEvidence sites terms offsets upper ranks cap=true ->
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 finite_memory_gamma cells memory ->
 machine_path_resource (memory_pipeline_prepare (memory_local_program problem) model)
 theta rho (fst beginning) (snd beginning) (round_core_model_request_size model) delivered departure ->
 memory_lr_observed_trace problem theta rho beginning (lr_service_initial theta) labels events after finish ->
 memory_lr_finite_maximal problem theta rho after finish ->
 memory_finished_at (memory_local_program problem) after /\ lr_service_clock finish<=flow_claimed witness.
Proof.
 cbn zeta; unfold memory_lr_input_bound_check; rewrite !andb_true_iff.
 intros [[Hsupport Hregisters] Hcomponents] Hr Hs Hu Hm Hservice Htrace Hmaximal.
 eapply (memory_lr_checked_finite_maximal_bound
 (memory_input_problem code model exit registers entry zero signed unsigned cells addressBudget)
 evidence theta rho g witness project dimensions file entry zero actualSigned actualUnsigned memory delivered departure
 valueEvidence sites terms offsets upper ranks cap labels events after finish).
 - exact Hcomponents.
 - apply memory_code_supported_sound; exact Hsupport.
 - exact Hservice.
 - apply memory_input_value_contains; assumption.
 - apply memory_input_pipeline_contains; assumption.
 - exact Htrace.
 - exact Hmaximal.
Qed.

From WcetProof Require Import MachineLRInfinite.
Theorem cfg_lr_input_no_infinite code model exit registers entry zero signed unsigned
 evidence theta rho g witness project dimensions initial rows sites terms offsets upper ranks cap
 file actualSigned actualUnsigned states services :
 cfg_lr_input_bound_check code model exit registers entry zero signed unsigned
 evidence theta rho g witness project dimensions initial rows sites terms offsets upper ranks cap=true ->
 states 0%nat=(OrderState (LoopState entry file zero) actualSigned actualUnsigned,machine_round_initial model file entry) ->
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 ~machine_lr_infinite_execution (CfgRound.cfg_prepare (order_code_image code) model)
 (fun state=>order_code_image code (order_pc state)<>None) theta rho states services.
Proof.
 unfold cfg_lr_input_bound_check; rewrite !andb_true_iff.
 intros [[[Hsupport Hregisters] Hinitial] Hcomponents] Hstart Hr Hs Hu.
 eapply (cfg_lr_checked_no_infinite (cfg_input_problem code model exit registers entry zero signed unsigned)
 evidence theta rho g witness project dimensions file entry zero actualSigned actualUnsigned states services
 initial rows sites terms offsets upper ranks cap); [exact Hcomponents|exact Hstart|].
 rewrite Hstart; eapply cfg_input_count_initial_contains; eassumption.
Qed.
Theorem memory_lr_input_no_infinite code model exit registers entry zero signed unsigned cells addressBudget
 evidence theta rho g witness project dimensions valueEvidence sites terms offsets upper ranks cap
 file actualSigned actualUnsigned memory states services :
 let program := memory_input_program code exit registers entry zero signed unsigned cells addressBudget in
 memory_lr_input_bound_check code model exit registers entry zero signed unsigned cells addressBudget
 evidence theta rho g witness project dimensions valueEvidence sites terms offsets upper ranks cap=true ->
 states 0%nat=((OrderState (LoopState entry file zero) actualSigned actualUnsigned,memory),machine_round_initial model file entry) ->
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 finite_memory_gamma cells memory ->
 ~machine_lr_infinite_execution (memory_pipeline_prepare program model)
 (fun state=>memory_cfg_image program (order_pc(fst state))<>None) theta rho states services.
Proof.
 cbn zeta; unfold memory_lr_input_bound_check; rewrite !andb_true_iff.
 intros [[Hsupport Hregisters] Hcomponents] Hstart Hr Hs Hu Hm.
 eapply (memory_lr_checked_no_infinite
 (memory_input_problem code model exit registers entry zero signed unsigned cells addressBudget)
 evidence theta rho g witness project dimensions file entry zero actualSigned actualUnsigned memory states services
 valueEvidence sites terms offsets upper ranks cap); [exact Hcomponents|exact Hstart|].
 rewrite Hstart; apply memory_input_value_contains; assumption.
Qed.
