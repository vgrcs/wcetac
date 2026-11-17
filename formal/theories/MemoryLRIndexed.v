(* SPDX-License-Identifier: BSD-3-Clause
   LR memory timing uses one verified edge table, not repeated graph-list
   indexing. Service assumptions and the semantic acceptance theorem are unchanged. *)
From Stdlib Require Import List Bool ZArith QArith.
From WcetProof Require Import Invariant Flow MachineRoundCore CollectingFinite
 AssemblyMemoryCFG MemoryCountLookup MemoryPipelineClosure MemoryPipelineInput
 MemoryPipelineInvariant MemoryPipelineBound MemoryFlowArrayBinding
 CfgFlowCapacity FlowCheckWork CfgLRBound CfgLRInputBound LRLabelCharges.
Local Open Scope Q_scope.
Definition memory_lr_components_indexed_check p evidence theta rho g witness project dimensions
 values sites terms offsets upper ranks cap :=
 lr_parameters_validb theta rho (round_core_model_request_size (memory_local_model p)) &&
 Z.eqb (memory_local_exit p) (memory_cfg_exit (memory_local_program p)) &&
 memory_local_check p evidence &&
 memory_flow_binding_indexed_ok p evidence
 (lr_label_delay theta rho (round_core_model_request_size (memory_local_model p))) g project dimensions &&
 memory_lookup_total_check (memory_local_program p) values sites terms offsets upper ranks cap &&
 cfg_flow_capacities_ok g upper cap && flow_complete_check g witness.
Theorem memory_lr_components_indexed_refines p evidence theta rho g witness project dimensions
 values sites terms offsets upper ranks cap :
 memory_lr_components_indexed_check p evidence theta rho g witness project dimensions
 values sites terms offsets upper ranks cap=true ->
 memory_lr_bound_components_check p evidence theta rho g witness project dimensions
 values sites terms offsets upper ranks cap=true.
Proof.
 unfold memory_lr_components_indexed_check,memory_lr_bound_components_check,memory_bound_components_check.
 rewrite !andb_true_iff.
 intros [[[[[[Hp He] Hi] Htiming] Hcounts] Hcap] Hlp].
 apply memory_flow_binding_indexed_refines in Htiming. tauto.
Qed.
Definition memory_lr_input_indexed_check code model exit registers entry zero signed unsigned cells addressBudget
 evidence theta rho g witness project dimensions values sites terms offsets upper ranks cap :=
 memory_code_supported code && collecting_finite_registers_admitb registers &&
 memory_lr_components_indexed_check
 (memory_input_problem code model exit registers entry zero signed unsigned cells addressBudget)
 evidence theta rho g witness project dimensions values sites terms offsets upper ranks cap.
Theorem memory_lr_input_indexed_refines code model exit registers entry zero signed unsigned cells addressBudget
 evidence theta rho g witness project dimensions values sites terms offsets upper ranks cap :
 memory_lr_input_indexed_check code model exit registers entry zero signed unsigned cells addressBudget
 evidence theta rho g witness project dimensions values sites terms offsets upper ranks cap=true ->
 memory_lr_input_bound_check code model exit registers entry zero signed unsigned cells addressBudget
 evidence theta rho g witness project dimensions values sites terms offsets upper ranks cap=true.
Proof.
 unfold memory_lr_input_indexed_check,memory_lr_input_bound_check; rewrite !andb_true_iff.
 intros [[Hcode Hregs] Hcheck]. apply memory_lr_components_indexed_refines in Hcheck; tauto.
Qed.
Print Assumptions memory_lr_input_indexed_refines.
