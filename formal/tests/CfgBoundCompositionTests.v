(* SPDX-License-Identifier: BSD-3-Clause
   Boundary regressions for the combined executable component predicate.
   General CFG execution coverage is established by the quantified theorems. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import Invariant Flow CfgLocalClosure CfgCollectingTests
 CfgFlowBindingTests CfgBoundComposition.
Import ListNotations.
Definition cfg_empty_flow := FlowGraph 1 0 0 [].
Definition cfg_empty_witness := FlowWitness [] [] [0] [] [] 0.
Definition cfg_empty_components := cfg_bound_components_check cfg_flow_terminal_problem
 cfg_flow_terminal_fixture 1 cfg_empty_flow cfg_empty_witness (fun _=>0%nat) (fun _=>Some [])
 (fst (cfg_local_entry cfg_flow_terminal_problem)) [fst (cfg_local_entry cfg_flow_terminal_problem)]
 [] [] [] 0 [] 0.
(* The existing flow profile requires distinct entry/exit vertices. A zero-step
   source cannot bypass this admission rule through the composition. *)
Example cfg_empty_components_reject_same_flow_endpoint : cfg_empty_components=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_combined_check_rejects_omitted_initial_annotation :
 cfg_bound_components_check cfg_flow_terminal_problem
 {| annotation_count:=0; entry_reference:=0; annotation_at:=fun _=>None; coverage_at:=fun _=>None |}
 1 cfg_empty_flow cfg_empty_witness (fun _=>0%nat) (fun _=>Some [])
 (fst (cfg_local_entry cfg_flow_terminal_problem)) [fst (cfg_local_entry cfg_flow_terminal_problem)]
 [] [] [] 0 [] 0=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_combined_check_rejects_negative_claim :
 cfg_bound_components_check cfg_flow_terminal_problem cfg_flow_terminal_fixture
 1 cfg_empty_flow (FlowWitness [] [] [0] [] [] (-1)) (fun _=>0%nat) (fun _=>Some [])
 (fst (cfg_local_entry cfg_flow_terminal_problem)) [fst (cfg_local_entry cfg_flow_terminal_problem)]
 [] [] [] 0 [] 0=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_combined_check_rejects_missing_count_invariant :
 cfg_bound_components_check cfg_flow_terminal_problem cfg_flow_terminal_fixture
 1 cfg_empty_flow cfg_empty_witness (fun _=>0%nat) (fun _=>Some [])
 (fst (cfg_local_entry cfg_flow_terminal_problem)) [] [] [] [] 0 [] 0=false.
Proof. vm_compute; reflexivity. Qed.
