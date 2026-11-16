(* SPDX-License-Identifier: BSD-3-Clause
   LR checking reuses indexed invariant/count and timing projection checks.
   Refinement retains the established LR theorem and independent model. *)
From Stdlib Require Import Bool.
From WcetProof Require Import MachineRoundCore CfgLocalClosure CfgInputAdmission
 CfgInputBound CfgBoundComposition CfgIndexedBound CfgLRBound CfgLRInputBound LRLabelCharges.
Definition cfg_lr_input_indexed_bound_check code model exit registers entry zero signed unsigned
 evidence theta rho g witness project dimensions initial rows value_entry value_refs
 sites terms offsets upper ranks cap :=
 lr_parameters_validb theta rho (round_core_model_request_size model) &&
 cfg_input_indexed_bound_check code model exit registers entry zero signed unsigned
 evidence (lr_label_delay theta rho (round_core_model_request_size model)) g witness project dimensions
 initial rows value_entry value_refs sites terms offsets upper ranks cap.
Theorem cfg_lr_input_indexed_bound_refines code model exit registers entry zero signed unsigned
 evidence theta rho g witness project dimensions initial rows value_entry value_refs
 sites terms offsets upper ranks cap :
 cfg_lr_input_indexed_bound_check code model exit registers entry zero signed unsigned
 evidence theta rho g witness project dimensions initial rows value_entry value_refs
 sites terms offsets upper ranks cap=true ->
 cfg_lr_input_bound_check code model exit registers entry zero signed unsigned
 evidence theta rho g witness project dimensions initial rows sites terms offsets upper ranks cap=true.
Proof.
 unfold cfg_lr_input_indexed_bound_check; rewrite andb_true_iff.
 intros [Hp Hcheck]; apply cfg_input_indexed_bound_refines in Hcheck.
 unfold cfg_input_bound_check in Hcheck.
 unfold cfg_lr_input_bound_check,cfg_lr_bound_components_check.
 cbn [cfg_input_problem cfg_local_model].
 rewrite Hp; exact Hcheck.
Qed.
