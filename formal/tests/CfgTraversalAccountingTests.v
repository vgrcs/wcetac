(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity AssemblyOrderValues AssemblyOrderTests
 CfgLocalTiming CfgSourceProjection CfgTraversalAccounting CfgProgressIntegrationTests.
Import ListNotations.
Open Scope Z_scope.

Example cfg_repeated_addresses_count_separately : cfg_visit_count [0] [0;4;8;0;4;8]=2.
Proof. reflexivity. Qed.
Example cfg_two_selected_sites_count_separately : cfg_visit_count [0;4] [0;4;8;0;4;8]=4.
Proof. reflexivity. Qed.

Theorem cfg_increasing_loop_pipeline_has_checked_bound parameters delay before clock labels events after finish :
 order_gamma (order_test_initial 0 0) (fst before) ->
 cfg_completed_trace order_up_program parameters delay before clock labels events after finish ->
 exists visits,cfg_trace_visits order_up_program parameters delay before visits after /\
 0<=cfg_visit_count [0] visits<=5.
Proof.
 intros Hinitial Htrace.
 eapply (cfg_checked_potential_bounds_pipeline_visits order_up_program parameters delay
 12 (order_test_initial 0 0) order_up_rows [0] [(R0,-1)] order_up_offsets 5);
 [exact order_up_affine_count|exact Hinitial|exact Htrace].
Qed.
