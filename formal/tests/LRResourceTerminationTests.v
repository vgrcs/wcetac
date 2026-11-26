(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List QArith.
From WcetProof Require Import CfgLRResourceTermination CfgLRResourceFinite
 CfgLRResourceRefinement CfgLocalClosure AssemblyOrderSemantics MachineResourceTrace.
Import ListNotations.

(* Terminality needs no fabricated service departure, even for the empty relation. *)
Example absent_source_zero_rounds p state service :
 cfg_local_program p (order_pc (fst state))=None ->
 cfg_resource_trace p 1 (fun _ _=>False) state service [] [] state service /\
 cfg_resource_maximal p 1 (fun _ _=>False) state service.
Proof.
 intro H; split; [constructor|apply cfg_resource_absent_maximal; exact H].
Qed.

(* An empty trace cannot manufacture a terminal state or change the clock/history. *)
Example empty_trace_preserves_source_and_service p rho departure before service events after finish :
 cfg_resource_trace p rho departure before service [] events after finish ->
 cfg_local_program p (order_pc (fst before))<>None ->
 cfg_local_program p (order_pc (fst after))<>None /\ service=finish.
Proof.
 intros H Hp.
 destruct (resource_trace_empty _ _ _ _ _ _ _ _ _ _ H eq_refl) as [-> ->].
 auto.
Qed.

(* Concatenation preserves the exact recorded events, including repeated records. *)
Example resource_append_preserves_duplicate_events p rho departure a sa b sb c sc l r event :
 cfg_resource_trace p rho departure a sa l [event] b sb ->
 cfg_resource_trace p rho departure b sb r [event] c sc ->
 cfg_resource_trace p rho departure a sa (l++r) [event;event] c sc.
Proof. intros H H0; exact (resource_trace_append _ _ _ _ _ _ _ _ _ _ _ _ _ _ H H0). Qed.
