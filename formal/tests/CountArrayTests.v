(* BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import Lists.List ZArith PArray.
From WcetProof Require Import Count CountArray.
Import ListNotations.
Open Scope Z_scope.

Definition ca_test_graph := CountGraph 3 1 [0%nat]
  [CountEdge 0 1 None; CountEdge 1 2 (Some 0%nat)].
Definition ca_test_witness := CountWitness [[0]; [0]; [1]] [1].

Example ca_accepts : check_count_indexed ca_test_graph ca_test_witness = true.
Proof. vm_compute; reflexivity. Qed.

Example ca_accepts_nonleast :
  check_count_indexed ca_test_graph (CountWitness [[2]; [3]; [5]] [7]) = true.
Proof. vm_compute; reflexivity. Qed.

Example ca_rejects_insufficient_bound :
  check_count_indexed ca_test_graph (CountWitness [[0]; [0]; [0]] [0]) = false.
Proof. vm_compute; reflexivity. Qed.

Example ca_rejects_missing_row :
  check_count_indexed ca_test_graph (CountWitness [[0]; [0]] [1]) = false.
Proof. vm_compute; reflexivity. Qed.

Example ca_rejects_short_row :
  check_count_indexed ca_test_graph (CountWitness [[0]; []; [1]] [1]) = false.
Proof. vm_compute; reflexivity. Qed.

Example ca_rejects_invalid_endpoint :
  check_count_indexed (CountGraph 2 1 [0%nat] [CountEdge 0 2 (Some 0%nat)])
    (CountWitness [[0]; [1]] [1]) = false.
Proof. vm_compute; reflexivity. Qed.

Example ca_rejects_invalid_dimension :
  check_count_indexed (CountGraph 2 1 [0%nat] [CountEdge 0 1 (Some 1%nat)])
    (CountWitness [[0]; [0]] [0]) = false.
Proof. vm_compute; reflexivity. Qed.

Example ca_rank_accepts :
  check_epsilon_rank_indexed ca_test_graph [1%nat; 0%nat; 0%nat] = true.
Proof. vm_compute; reflexivity. Qed.

Example ca_rank_rejects_cycle :
  check_epsilon_rank_indexed (CountGraph 1 0 [0%nat] [CountEdge 0 0 None]) [0%nat] = false.
Proof. vm_compute; reflexivity. Qed.

Example ca_zero_counter_dimensions :
  check_count_indexed (CountGraph 1 0 [0%nat] [CountEdge 0 0 None])
    (CountWitness [[]] []) = true.
Proof. vm_compute; reflexivity. Qed.

Example ca_empty_array_roundtrip :
  match count_array_of_list 99 ([] : list Z) with
  | Some a => count_array_list a = []
  | None => False
  end.
Proof. vm_compute; reflexivity. Qed.

Example ca_large_integer_roundtrip :
  match count_array_of_list 0 [9007199254740993; -9007199254740995; 0] with
  | Some a => count_array_list a = [9007199254740993; -9007199254740995; 0]
  | None => False
  end.
Proof. vm_compute; reflexivity. Qed.

Example ca_rejects_dimension_wraparound :
  count_array_dimension_ok (Z.to_nat Uint63.wB) = false.
Proof.
  unfold count_array_dimension_ok.
  rewrite Z2Nat.id by (unfold Uint63.wB; discriminate).
  apply Z.ltb_irrefl.
Qed.

Example ca_measured_obligations :
  check_count_indexed_with_work ca_test_graph ca_test_witness = (true, 6%nat).
Proof. vm_compute; reflexivity. Qed.

Example ca_measured_rank_edges :
  check_epsilon_rank_indexed_with_work ca_test_graph [1%nat; 0%nat; 0%nat] = (true, 2%nat).
Proof. vm_compute; reflexivity. Qed.

Print Assumptions check_count_array_refines.
Print Assumptions check_epsilon_rank_array_refines.
Print Assumptions count_array_of_list_view.
Print Assumptions check_count_indexed_refines.
Print Assumptions check_epsilon_rank_indexed_refines.
Print Assumptions checked_array_prefix_bound.
Print Assumptions checked_array_no_arbitrarily_long_prefix.
Print Assumptions check_count_array_with_work_exact_visits.
Print Assumptions check_count_indexed_with_work_refines.
Print Assumptions check_epsilon_rank_indexed_with_work_refines.
