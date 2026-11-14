(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import AssemblyOrderSemantics AssemblyMemoryCFG AssemblyMemoryCFGTests
 MemoryPipelineRoundTests MemoryPipelineProjection MemoryPipelineCount PotentialCount.
Import ListNotations.
Open Scope Z_scope.
Definition memory_count_self_problem := MemoryCfgProblem
 (fun pc=>if Z.eqb pc 0 then Some(MemoryCfgOrder(OrderBranch Always 0)) else None)
 4 1 8 memory_cfg_test_initial.
Example memory_self_branch_is_source_visit :
 memory_source_visits memory_count_self_problem memory_round_test_state [0] memory_round_test_state.
Proof. econstructor; [reflexivity|constructor]. Qed.
Example memory_self_branch_counted_twice :
 counted_path(memory_source_step memory_count_self_problem)(memory_source_increment(fun _=>1))
 memory_round_test_state memory_round_test_state 2 2.
Proof.
 change(counted_path(memory_source_step memory_count_self_problem)(memory_source_increment(fun _=>1))
 memory_round_test_state memory_round_test_state (memory_visit_count(fun _=>1)[0;0])(length[0;0])).
 apply memory_source_visits_counted. econstructor; [reflexivity|].
 exact memory_self_branch_is_source_visit.
Qed.
