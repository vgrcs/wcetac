(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics
  AssemblyValues AssemblyValueAnalysis AssemblyValueAnalysisTests
  PotentialCount AssemblyPotential AssemblyPotentialInference AssemblyPotentialTests
  CountProgress AssemblyProgress AssemblyProgressInference.
Import ListNotations.
Open Scope Z_scope.

Definition progress_test_ranks := [(0,1);(4,0);(8,3);(12,2);(16,0)].
Example progress_countdown_checked :
  assembly_total_check values_test_program 16 (values_test_initial 3) (count_test_rows 3)
    [4] R0 [] 3 progress_test_ranks 3 = true.
Proof. vm_compute. reflexivity. Qed.
Example progress_inferred_cap :
  option_map snd (progress_infer 10 values_test_program 16 (count_test_rows 3) [4]) = Some 3.
Proof. vm_compute. reflexivity. Qed.
Example progress_total_producer :
  option_map (fun e => witness_upper (total_count_witness e))
    (assembly_total_analyze 20 10 10 values_test_program 16 (values_test_initial 3) [4]) = Some 3.
Proof. vm_compute. reflexivity. Qed.
Example progress_million_same_cap :
  option_map snd (progress_infer 10 values_test_program 16 (count_test_rows 1000000) [4]) = Some 3.
Proof. vm_compute. reflexivity. Qed.
Example progress_missing_ranks_rejected :
  progress_check values_test_program 16 (count_test_rows 3) [4] [] 3 = false.
Proof. vm_compute. reflexivity. Qed.
Example progress_equal_uncounted_ranks_rejected :
  progress_check values_test_program 16 (count_test_rows 3) [4] [(0,0);(8,3);(12,2)] 3 = false.
Proof. vm_compute. reflexivity. Qed.
Example progress_understated_cap_rejected :
  progress_check values_test_program 16 (count_test_rows 3) [4] progress_test_ranks 2 = false.
Proof. vm_compute. reflexivity. Qed.
Example progress_negative_rank_rejected :
  progress_check values_test_program 16 (count_test_rows 3) [4] ((4,-1)::progress_test_ranks) 3 = false.
Proof. vm_compute. reflexivity. Qed.
Example progress_negative_cap_rejected :
  progress_check values_test_program 16 (count_test_rows 3) [4] progress_test_ranks (-1) = false.
Proof. vm_compute. reflexivity. Qed.
Example progress_counted_edges_may_reset_rank :
  potential_offset progress_test_ranks 4 < potential_offset progress_test_ranks 8 /\
  progress_check values_test_program 16 (count_test_rows 3) [4] progress_test_ranks 3 = true.
Proof. vm_compute. split; reflexivity. Qed.
Example progress_search_budget_unknown :
  progress_infer 0 values_test_program 16 (count_test_rows 3) [4] = None.
Proof. vm_compute. reflexivity. Qed.
Example progress_uncounted_infinite_loop_rejected :
  progress_infer 10 (fun p => if p =? 0 then Some (LoopBranchNE 0) else None) 4 [values_test_initial 3] [4] = None.
Proof. vm_compute. reflexivity. Qed.
(* Rank obligations on this counted edge alone are vacuous. The independent
   exit check still rejects a designation with an actual instruction there. *)
Example progress_false_terminal_rejected :
  progress_check (fun p => if p =? 0 then Some (LoopBranchNE 0) else None)
    0 [values_test_initial 3] [0] [] 0 = false.
Proof. vm_compute. reflexivity. Qed.
Example progress_changed_site_rejected :
  progress_check values_test_program 16 (count_test_rows 3) [12] progress_test_ranks 3 = false.
Proof. vm_compute. reflexivity. Qed.

Theorem progress_countdown_terminates s : value_gamma (values_test_initial 3) s ->
  exists t count length,
    counted_path (loop_step values_test_program) (potential_increment [4]) s t count length /\
    loop_pc t=16 /\ loop_next values_test_program t=None /\ 0 <= count <= 3.
Proof. eapply assembly_total_terminates; exact progress_countdown_checked. Qed.
Theorem progress_countdown_no_infinite run : value_gamma (values_test_initial 3) (run 0%nat) ->
  ~ (forall n, loop_step values_test_program (run n) (run (S n))).
Proof. eapply assembly_total_no_infinite; exact progress_countdown_checked. Qed.
Theorem progress_countdown_step_bound s t count length :
  value_gamma (values_test_initial 3) s ->
  counted_path (loop_step values_test_program) (potential_increment [4]) s t count length ->
  (length <= 15)%nat.
Proof. eapply assembly_total_prefix_length with (upper:=3) (cap:=3); exact progress_countdown_checked. Qed.
