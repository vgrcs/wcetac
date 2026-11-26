(* SPDX-License-Identifier: BSD-3-Clause
   Independent typed input discharges instruction admission and initialization.
   Resource assumptions describe the selected LR model, not certificate data. *)
From Stdlib Require Import List Bool ZArith QArith Sorting.Permutation.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore
 CollectingFinite AssemblyValueSemantics AssemblyOrderSemantics AssemblyOrderValues
 AssemblyOrderImage AssemblyMemoryCFG WordMemoryFinite Flow
 CfgInputAdmission CfgLocalClosure CfgMaximalExecution
 MemoryPipelineInput MemoryPipelineRound MemoryPipelineClosure MemoryPipelineMaximal
 MachineLRPaths LRSemantics CfgLRFlow CfgLRMaximal CfgLRBound CfgLRInputBound
 RoundRobinResource RoundRobinMachineService MachineRoundRobin
 CfgRoundRobinProgress CfgRoundRobinMaximal CfgRoundRobinBound.
Local Open Scope Q_scope.
Theorem cfg_rr_input_maximal_bound code model exit registers entry zero signed unsigned
 evidence units others target population g witness project dimensions initial rows sites terms offsets upper ranks cap
 file actualSigned actualUnsigned labels events after resource :
 let problem := cfg_input_problem code model exit registers entry zero signed unsigned in
 let beginning := (OrderState (LoopState entry file zero) actualSigned actualUnsigned,machine_round_initial model file entry) in
 cfg_lr_input_bound_check code model exit registers entry zero signed unsigned
 evidence (rr_machine_theta population) (rr_machine_rho population) g witness project dimensions initial rows sites terms offsets upper ranks cap=true ->
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size model=rr_qnat units ->
 cfg_rr_trace problem units others target beginning (rr_machine_initial population) labels events after resource ->
 cfg_rr_finite_maximal problem units others target after resource ->
 cfg_finished_at (order_code_image code) exit after /\ rr_qnat(rr_machine_now resource)<=flow_claimed witness.
Proof.
 cbn zeta; unfold cfg_lr_input_bound_check; rewrite !andb_true_iff.
 intros [[[Hsupport Hregisters] Hinitial] Hcomponents] Hr Hs Hu Hpositive Hnd Hin Hsize Htrace Hmaximal.
 eapply (cfg_rr_checked_finite_maximal_bound (cfg_input_problem code model exit registers entry zero signed unsigned)
 evidence units others target population g witness project dimensions file entry zero actualSigned actualUnsigned
 initial rows sites terms offsets upper ranks cap labels events after resource).
 - exact Hcomponents.
 - exact Hpositive.
 - exact Hnd.
 - exact Hin.
 - exact Hsize.
 - apply cfg_code_supported_sound; exact Hsupport.
 - eapply cfg_input_count_initial_contains; eassumption.
 - apply cfg_input_pipeline_contains; assumption.
 - exact Htrace.
 - exact Hmaximal.
Qed.

Theorem memory_rr_input_maximal_bound code model exit registers entry zero signed unsigned cells addressBudget
 evidence units others target population g witness project dimensions valueEvidence sites terms offsets upper ranks cap
 file actualSigned actualUnsigned memory labels events after resource :
 let problem := memory_input_problem code model exit registers entry zero signed unsigned cells addressBudget in
 let beginning := ((OrderState (LoopState entry file zero) actualSigned actualUnsigned,memory),machine_round_initial model file entry) in
 memory_lr_input_bound_check code model exit registers entry zero signed unsigned cells addressBudget
 evidence (rr_machine_theta population) (rr_machine_rho population) g witness project dimensions valueEvidence sites terms offsets upper ranks cap=true ->
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 finite_memory_gamma cells memory ->
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size model=rr_qnat units ->
 memory_rr_trace problem units others target beginning (rr_machine_initial population) labels events after resource ->
 memory_rr_finite_maximal problem units others target after resource ->
 memory_finished_at (memory_local_program problem) after /\ rr_qnat(rr_machine_now resource)<=flow_claimed witness.
Proof.
 cbn zeta; unfold memory_lr_input_bound_check; rewrite !andb_true_iff.
 intros [[Hsupport Hregisters] Hcomponents] Hr Hs Hu Hm Hpositive Hnd Hin Hsize Htrace Hmaximal.
 eapply (memory_rr_checked_finite_maximal_bound
 (memory_input_problem code model exit registers entry zero signed unsigned cells addressBudget)
 evidence units others target population g witness project dimensions file entry zero actualSigned actualUnsigned memory
 valueEvidence sites terms offsets upper ranks cap labels events after resource).
 - exact Hcomponents.
 - exact Hpositive.
 - exact Hnd.
 - exact Hin.
 - exact Hsize.
 - apply memory_code_supported_sound; exact Hsupport.
 - apply memory_input_value_contains; assumption.
 - apply memory_input_pipeline_contains; assumption.
 - exact Htrace.
 - exact Hmaximal.
Qed.


Theorem cfg_rr_input_no_infinite code model exit registers entry zero signed unsigned
 evidence units others target population g witness project dimensions initial rows sites terms offsets upper ranks cap
 file actualSigned actualUnsigned states resources :
 cfg_lr_input_bound_check code model exit registers entry zero signed unsigned
 evidence (rr_machine_theta population) (rr_machine_rho population) g witness project dimensions initial rows sites terms offsets upper ranks cap=true ->
 states 0%nat=(OrderState (LoopState entry file zero) actualSigned actualUnsigned,machine_round_initial model file entry) ->
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 resources 0%nat=rr_machine_initial population ->
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size model=rr_qnat units ->
 ~machine_rr_infinite (CfgRound.cfg_prepare (order_code_image code) model)
 (fun state=>order_code_image code (order_pc state)<>None) units others target states resources.
Proof.
 unfold cfg_lr_input_bound_check; rewrite !andb_true_iff.
 intros [[[Hsupport Hregisters] Hinitial] Hcomponents] Hstart Hr Hs Hu Hresource Hpositive Hnd Hin Hsize.
 eapply (cfg_rr_checked_no_infinite (cfg_input_problem code model exit registers entry zero signed unsigned)
 evidence units others target population g witness project dimensions file entry zero actualSigned actualUnsigned states resources
 initial rows sites terms offsets upper ranks cap); try eassumption.
 rewrite Hstart; eapply cfg_input_count_initial_contains; eassumption.
Qed.
Theorem memory_rr_input_no_infinite code model exit registers entry zero signed unsigned cells addressBudget
 evidence units others target population g witness project dimensions valueEvidence sites terms offsets upper ranks cap
 file actualSigned actualUnsigned memory states resources :
 let program := memory_input_program code exit registers entry zero signed unsigned cells addressBudget in
 memory_lr_input_bound_check code model exit registers entry zero signed unsigned cells addressBudget
 evidence (rr_machine_theta population) (rr_machine_rho population) g witness project dimensions valueEvidence sites terms offsets upper ranks cap=true ->
 states 0%nat=((OrderState (LoopState entry file zero) actualSigned actualUnsigned,memory),machine_round_initial model file entry) ->
 machine_registers_gamma (collecting_finite_registers_meaning registers) file ->
 order_flag_gamma signed actualSigned -> order_flag_gamma unsigned actualUnsigned ->
 finite_memory_gamma cells memory ->
 resources 0%nat=rr_machine_initial population ->
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size model=rr_qnat units ->
 ~machine_rr_infinite (memory_pipeline_prepare program model)
 (fun state=>memory_cfg_image program (order_pc(fst state))<>None) units others target states resources.
Proof.
 cbn zeta; unfold memory_lr_input_bound_check; rewrite !andb_true_iff.
 intros [[Hsupport Hregisters] Hcomponents] Hstart Hr Hs Hu Hm Hresource Hpositive Hnd Hin Hsize.
 eapply (memory_rr_checked_no_infinite
 (memory_input_problem code model exit registers entry zero signed unsigned cells addressBudget)
 evidence units others target population g witness project dimensions file entry zero actualSigned actualUnsigned memory states resources
 valueEvidence sites terms offsets upper ranks cap); try eassumption.
 rewrite Hstart; apply memory_input_value_contains; assumption.
Qed.
