From Stdlib Require Import Lists.List ZArith.
From WcetProof Require Import Count.
Import ListNotations.
Open Scope Z_scope.

Definition count_test_graph := CountGraph 3 1 [0%nat]
  [CountEdge 0 1 None; CountEdge 1 2 (Some 0%nat)].
Definition count_test_witness := CountWitness [[0]; [0]; [1]] [1].
Example count_accepts : check_count count_test_graph count_test_witness = true.
Proof. vm_compute; reflexivity. Qed.
Example count_accepts_nonleast :
  check_count count_test_graph (CountWitness [[2]; [3]; [5]] [7]) = true.
Proof. vm_compute; reflexivity. Qed.
Example count_rejects_small_bound :
  check_count count_test_graph (CountWitness [[0]; [0]; [0]] [0]) = false.
Proof. vm_compute; reflexivity. Qed.
Example count_rejects_missing_row :
  check_count count_test_graph (CountWitness [[0]; [0]] [1]) = false.
Proof. vm_compute; reflexivity. Qed.
Example count_rejects_invalid_dimension :
  check_count (CountGraph 2 1 [0%nat] [CountEdge 0 1 (Some 1%nat)])
    (CountWitness [[0]; [0]] [0]) = false.
Proof. vm_compute; reflexivity. Qed.
Example epsilon_rank_accepts : check_epsilon_rank count_test_graph [1%nat; 0%nat; 0%nat] = true.
Proof. vm_compute; reflexivity. Qed.
Example epsilon_rank_rejects_cycle :
  check_epsilon_rank (CountGraph 1 0 [0%nat] [CountEdge 0 0 None]) [0%nat] = false.
Proof. vm_compute; reflexivity. Qed.
Example count_only_does_not_exclude_epsilon_cycle :
  check_count (CountGraph 1 0 [0%nat] [CountEdge 0 0 None]) (CountWitness [[]] []) = true.
Proof. vm_compute; reflexivity. Qed.
Print Assumptions checked_prefix_bound.
Print Assumptions checked_no_arbitrarily_long_prefix.
