(* SPDX-License-Identifier: BSD-3-Clause
   Independent typed input discharges instruction admission and initialization.
   Resource assumptions describe the selected LR model, not certificate data. *)
From Stdlib Require Import List Bool ZArith QArith.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore
 CollectingFinite AssemblyValueSemantics AssemblyOrderSemantics AssemblyOrderValues
 AssemblyOrderImage AssemblyMemoryCFG WordMemoryFinite Flow
 CfgInputAdmission CfgLocalClosure CfgMaximalExecution
 MemoryPipelineInput MemoryPipelineRound MemoryPipelineClosure MemoryPipelineMaximal
 MachineLRPaths LRSemantics CfgLRFlow CfgLRMaximal CfgLRBound CfgLRInputBound
 MachineLRCoherent MachineLRCoherentObserved CfgLRCoherentProgress CfgLRCoherentMaximal CfgLRCoherentBound.
Local Open Scope Q_scope.
Theorem cfg_coherent_input_maximal_bound code model exit registers entry zero signed unsigned
 evidence theta rho g witness project dimensions initial rows sites terms offsets upper ranks cap
 file actualSigned actualUnsigned delivered departure labels events after finish :
 let problem := cfg_input_problem code model exit registers entry zero signed unsigned in
 let beginning := (OrderState (LoopState entry file zero) actualSigned actualUnsigned,machine_round_initial model file entry) in
 cfg_lr_input_bound_check code model exit registers entry zero signed unsigned
 evidence theta rho g witness project dimensions initial rows sites terms offsets upper ranks cap=true ->
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 machine_coherent_resource (CfgRound.cfg_prepare (order_code_image code) model)
 theta rho departure (fst beginning) (snd beginning) (round_core_model_request_size model) delivered ->
 cfg_lr_coherent_observed problem theta rho departure beginning (lr_service_initial theta) labels events after finish ->
 cfg_coherent_finite_maximal problem theta rho departure after finish ->
 cfg_finished_at (order_code_image code) exit after /\ lr_service_clock finish<=flow_claimed witness.
Proof.
 cbn zeta; unfold cfg_lr_input_bound_check; rewrite !andb_true_iff.
 intros [[[Hsupport Hregisters] Hinitial] Hcomponents] Hr Hs Hu Hservice Htrace Hmaximal.
 eapply (cfg_coherent_checked_finite_maximal_bound (cfg_input_problem code model exit registers entry zero signed unsigned)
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

Theorem memory_coherent_input_maximal_bound code model exit registers entry zero signed unsigned cells addressBudget
 evidence theta rho g witness project dimensions valueEvidence sites terms offsets upper ranks cap
 file actualSigned actualUnsigned memory delivered departure labels events after finish :
 let problem := memory_input_problem code model exit registers entry zero signed unsigned cells addressBudget in
 let beginning := ((OrderState (LoopState entry file zero) actualSigned actualUnsigned,memory),machine_round_initial model file entry) in
 memory_lr_input_bound_check code model exit registers entry zero signed unsigned cells addressBudget
 evidence theta rho g witness project dimensions valueEvidence sites terms offsets upper ranks cap=true ->
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 finite_memory_gamma cells memory ->
 machine_coherent_resource (memory_pipeline_prepare (memory_local_program problem) model)
 theta rho departure (fst beginning) (snd beginning) (round_core_model_request_size model) delivered ->
 memory_lr_coherent_observed problem theta rho departure beginning (lr_service_initial theta) labels events after finish ->
 memory_coherent_finite_maximal problem theta rho departure after finish ->
 memory_finished_at (memory_local_program problem) after /\ lr_service_clock finish<=flow_claimed witness.
Proof.
 cbn zeta; unfold memory_lr_input_bound_check; rewrite !andb_true_iff.
 intros [[Hsupport Hregisters] Hcomponents] Hr Hs Hu Hm Hservice Htrace Hmaximal.
 eapply (memory_coherent_checked_finite_maximal_bound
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

Theorem cfg_coherent_input_no_infinite code model exit registers entry zero signed unsigned
 evidence theta rho g witness project dimensions initial rows sites terms offsets upper ranks cap
 file actualSigned actualUnsigned departure states services :
 cfg_lr_input_bound_check code model exit registers entry zero signed unsigned
 evidence theta rho g witness project dimensions initial rows sites terms offsets upper ranks cap=true ->
 states 0%nat=(OrderState (LoopState entry file zero) actualSigned actualUnsigned,machine_round_initial model file entry) ->
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 ~machine_lr_coherent_infinite (CfgRound.cfg_prepare (order_code_image code) model)
 (fun state=>order_code_image code (order_pc state)<>None) theta rho departure states services.
Proof.
 intros Hcheck Hstart Hr Hs Hu Hrun.
 eapply (cfg_lr_input_no_infinite code model exit registers entry zero signed unsigned
 evidence theta rho g witness project dimensions initial rows sites terms offsets upper ranks cap
 file actualSigned actualUnsigned states services); try eassumption.
 eapply machine_coherent_infinite_projects; exact Hrun.
Qed.
Theorem memory_coherent_input_no_infinite code model exit registers entry zero signed unsigned cells addressBudget
 evidence theta rho g witness project dimensions valueEvidence sites terms offsets upper ranks cap
 file actualSigned actualUnsigned memory departure states services :
 let program := memory_input_program code exit registers entry zero signed unsigned cells addressBudget in
 memory_lr_input_bound_check code model exit registers entry zero signed unsigned cells addressBudget
 evidence theta rho g witness project dimensions valueEvidence sites terms offsets upper ranks cap=true ->
 states 0%nat=((OrderState (LoopState entry file zero) actualSigned actualUnsigned,memory),machine_round_initial model file entry) ->
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 finite_memory_gamma cells memory ->
 ~machine_lr_coherent_infinite (memory_pipeline_prepare program model)
 (fun state=>memory_cfg_image program (order_pc(fst state))<>None) theta rho departure states services.
Proof.
 cbn zeta; intros Hcheck Hstart Hr Hs Hu Hm Hrun.
 eapply (memory_lr_input_no_infinite code model exit registers entry zero signed unsigned cells addressBudget
 evidence theta rho g witness project dimensions valueEvidence sites terms offsets upper ranks cap
 file actualSigned actualUnsigned memory states services); try eassumption.
 eapply machine_coherent_infinite_projects; exact Hrun.
Qed.
Print Assumptions cfg_coherent_input_maximal_bound.
Print Assumptions memory_coherent_input_maximal_bound.
Print Assumptions cfg_coherent_input_no_infinite.
Print Assumptions memory_coherent_input_no_infinite.
