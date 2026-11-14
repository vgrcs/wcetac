(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics
  AssemblyValues AssemblyValueAnalysis AssemblyValueAnalysisTests
  PotentialCount AssemblyPotential AssemblyPotentialInference.
Import ListNotations.
Open Scope Z_scope.

Definition count_test_rows upper :=
  match values_test_result upper with Some rows => rows | None => [] end.
Definition count_test_infer upper sites :=
  potential_infer 10 values_test_program 16 (values_test_initial upper) (count_test_rows upper) sites.

Example count_inferred_body : option_map witness_upper (count_test_infer 3 [4]) = Some 3.
Proof. vm_compute. reflexivity. Qed.
Example count_inferred_branch_visits : option_map witness_upper (count_test_infer 3 [12]) = Some 3.
Proof. vm_compute. reflexivity. Qed.
Example count_inferred_header_visits : option_map witness_upper (count_test_infer 3 [0]) = Some 3.
Proof. vm_compute. reflexivity. Qed.
Example count_million_no_unfolding : option_map witness_upper (count_test_infer 1000000 [4]) = Some 1000000.
Proof. vm_compute. reflexivity. Qed.
Example count_branch_offsets_necessary :
  potential_check values_test_program 16 (values_test_initial 3) (count_test_rows 3)
    [12] R0 [] 3 = false.
Proof. vm_compute. reflexivity. Qed.
Example count_supplied_branch_offsets :
  potential_check values_test_program 16 (values_test_initial 3) (count_test_rows 3)
    [12] R0 [(8,1);(12,1)] 3 = true.
Proof. vm_compute. reflexivity. Qed.
Example count_understated_bound_rejected :
  potential_check values_test_program 16 (values_test_initial 3) (count_test_rows 3)
    [4] R0 [] 2 = false.
Proof. vm_compute. reflexivity. Qed.
Example count_wrong_offsets_rejected :
  potential_check values_test_program 16 (values_test_initial 3) (count_test_rows 3)
    [12] R0 [(8,1);(12,0)] 3 = false.
Proof. vm_compute. reflexivity. Qed.
Example count_negative_potential_rejected :
  potential_check values_test_program 16 (values_test_initial 3) (count_test_rows 3)
    [4] R0 [(16,-1)] 3 = false.
Proof. vm_compute. reflexivity. Qed.
Example count_omitted_value_rows_rejected :
  potential_check values_test_program 16 (values_test_initial 3) [values_test_initial 3]
    [4] R0 [] 3 = false.
Proof. vm_compute. reflexivity. Qed.
Example count_pc_register_rejected :
  potential_check values_test_program 16 (values_test_initial 3) (count_test_rows 3)
    [4] PC [] 3 = false.
Proof. vm_compute. reflexivity. Qed.
Example count_wrap_rejected :
  potential_update (ValueState 0 (fun _ => SignedInterval word_minimum word_minimum) false)
    R0 R0 R0 (-1) = None.
Proof. vm_compute. reflexivity. Qed.
Example count_alias_effect :
  potential_update (ValueState 0 (fun _ => SignedInterval 1 3) false) R10 SL SL (-1) = Some (-1).
Proof. vm_compute. reflexivity. Qed.
Example count_infinite_counted_loop_unknown :
  potential_infer 4 (fun _ => Some (LoopBranchNE 0)) 4
    (values_test_initial 3) [values_test_initial 3] [0] = None.
Proof. vm_compute. reflexivity. Qed.
Example count_exhausted_search_unknown :
  count_test_infer 3 [4] <> None /\
  potential_infer 0 values_test_program 16 (values_test_initial 3) (count_test_rows 3) [12] = None.
Proof. vm_compute. split; discriminate || reflexivity. Qed.

Example count_nonleast_value_invariant :
  potential_check values_test_program 16 (values_test_initial 3) (count_test_rows 100)
    [4] R0 [] 3 = true.
Proof. vm_compute. reflexivity. Qed.
Example count_duplicate_sites_do_not_double_charge :
  option_map witness_upper (count_test_infer 3 [4;4]) = Some 3.
Proof. vm_compute. reflexivity. Qed.
Example count_insufficient_template_unknown : count_test_infer 3 [4;12] = None.
Proof. vm_compute. reflexivity. Qed.
Example count_composed_producer :
  option_map (fun result => witness_upper (snd result))
    (assembly_count_analyze 20 10 values_test_program 16 (values_test_initial 3) [12]) = Some 3.
Proof. vm_compute. reflexivity. Qed.
(* Zero-count divergence remains possible; a count certificate is not a
   termination certificate. Here pc=4 is never visited by the pc=0 self-loop. *)
Example count_does_not_claim_termination :
  potential_check (fun _ => Some (LoopBranchNE 0)) 4
    (values_test_initial 3) [values_test_initial 3] [4] R0 [] 3 = true.
Proof. vm_compute. reflexivity. Qed.

(* For arbitrary concrete initial values represented by the inferred interval,
   every prefix has at most three visits to the actual branch instruction. *)
Theorem count_executable_checker_example s t count length :
  value_gamma (values_test_initial 3) s ->
  counted_path (loop_step values_test_program) (potential_increment [12]) s t count length ->
  0 <= count <= 3.
Proof.
  eapply potential_check_prefix_bound with (exit:=16) (rows:=count_test_rows 3)
    (r:=R0) (offsets:=[(8,1);(12,1)]).
  exact count_supplied_branch_offsets.
Qed.
