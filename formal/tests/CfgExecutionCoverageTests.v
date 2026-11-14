(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import Invariant CfgLocalClosure CfgCheckedInvariant CfgLocalTiming
 CfgCollectingTests CfgCheckedInvariantTests CfgExecutionCoverage.
Import ListNotations.
Definition cfg_present_exit_problem := CfgLocalProblem (cfg_local_program cfg_demo)
 (cfg_local_model cfg_demo) (cfg_local_addresses cfg_demo) 0 (cfg_local_entry cfg_demo).
Definition cfg_false_terminal_evidence : invariant_evidence cfg_annotation :=
 {| annotation_count:=1; entry_reference:=0;
 annotation_at:=fun i=>if Nat.eqb i 0 then Some (cfg_local_entry cfg_demo) else None;
 coverage_at:=fun i=>if Nat.eqb i 0 then Some [] else None |}.
Example cfg_present_exit_is_not_abstract_terminal :
 cfg_local_terminal cfg_present_exit_problem (cfg_local_entry cfg_demo)=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_present_exit_still_has_successors :
 option_map (@length (option cfg_annotation))
 (cfg_local_successors cfg_present_exit_problem (cfg_local_entry cfg_demo))=Some 2%nat.
Proof. vm_compute; reflexivity. Qed.
Example cfg_false_terminal_evidence_rejected :
 cfg_local_check cfg_present_exit_problem cfg_false_terminal_evidence=false.
Proof. vm_compute; reflexivity. Qed.
Theorem cfg_checked_countdown_running_coverage evidence n delay clock labels events after finish :
 cfg_local_check cfg_demo evidence=true -> (1<=n<=3)%Z ->
 cfg_running_trace (cfg_local_program cfg_demo) (cfg_local_model cfg_demo) delay
 (cfg_entry_state n,cfg_entry_core n) clock labels events after finish ->
 cfg_checked_covered evidence after.
Proof.
 intros Hcheck Hn Htrace.
 eapply cfg_checked_initial_running_trace_covered; [exact Hcheck|apply cfg_demo_entry_contains; exact Hn|exact Htrace].
Qed.
