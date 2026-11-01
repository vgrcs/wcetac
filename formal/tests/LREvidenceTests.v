(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith List Lia Lqa.
From WcetProof Require Import LRArithmetic LREvidence.
Import ListNotations.
Local Open Scope Q_scope.

Definition lr_test_first : lr_local_input :=
  {| lr_arrival_upper := 0; lr_previous_upper := 0; lr_size_upper := 1 |}.
Definition lr_test_next : lr_local_input :=
  {| lr_arrival_upper := 1; lr_previous_upper := 4; lr_size_upper := 1 |}.
Definition lr_test_fractional : lr_local_input :=
  {| lr_arrival_upper := 3; lr_previous_upper := 5; lr_size_upper := 1#2 |}.

Example lr_empty_evidence_accepts : check_lr_evidence 1 (1#2) [] [] = true.
Proof. reflexivity. Qed.
Example lr_empty_evidence_zero_work : check_lr_evidence_with_work 1 (1#2) [] [] = (true,0%nat).
Proof. reflexivity. Qed.
Example lr_empty_evidence_still_checks_model : check_lr_evidence 1 0 [] [] = false.
Proof. reflexivity. Qed.
Example lr_nonleast_envelopes_accept :
  check_lr_evidence 1 (1#2) [lr_test_first; lr_test_next] [4;7] = true.
Proof. reflexivity. Qed.
Example lr_missing_envelope_rejected :
  check_lr_evidence 1 (1#2) [lr_test_first; lr_test_next] [4] = false.
Proof. reflexivity. Qed.
Example lr_extra_envelope_rejected :
  check_lr_evidence 1 (1#2) [lr_test_first] [4;7] = false.
Proof. reflexivity. Qed.
Example lr_inherited_boundary_cannot_be_reset :
  check_lr_obligation 1 (1#2) lr_test_next 5 = false.
Proof. reflexivity. Qed.
Example lr_fractional_witness_accepts :
  check_lr_obligation (1#2) 2 lr_test_fractional (11#2) = true.
Proof. reflexivity. Qed.
Example lr_understated_fractional_witness_rejected :
  check_lr_obligation (1#2) 2 lr_test_fractional 5 = false.
Proof. reflexivity. Qed.
Example lr_negative_size_rejected :
  check_lr_obligation 1 (1#2)
    {| lr_arrival_upper := 0; lr_previous_upper := 0; lr_size_upper := -1 |} 10 = false.
Proof. reflexivity. Qed.
Example lr_translated_negative_clocks_accept :
  check_lr_obligation (1#2) 2 (lr_shift_local (-10) lr_test_fractional) ((11#2) + (-10)) = true.
Proof. rewrite checked_lr_common_clock_translation. exact lr_fractional_witness_accepts. Qed.
Example lr_one_visit_per_explicit_row :
  check_lr_evidence_with_work 1 (1#2) [lr_test_first; lr_test_next] [4;7] = (true,2%nat).
Proof. reflexivity. Qed.

Example lr_test_chain : lr_envelope_chain 0 [lr_test_first;lr_test_next] [4;7].
Proof. constructor; [reflexivity|]. constructor; [reflexivity|constructor]. Qed.
Example lr_nonleast_chain_dominates_exact_recurrence :
  lr_exact_chain_end 1 (1#2) 0 [lr_test_first;lr_test_next] <= 7.
Proof.
  change (lr_exact_chain_end 1 (1#2) 0 [lr_test_first;lr_test_next] <=
    lr_supplied_chain_end 0 [4;7]).
  eapply checked_lr_chain_dominates; [exact lr_nonleast_envelopes_accept|exact lr_test_chain|].
  apply Qle_refl.
Qed.
Example lr_empty_chain_preserves_boundary :
  lr_exact_chain_end 1 (1#2) 2 [] <= lr_supplied_chain_end 3 [].
Proof. change ((2:Q) <= 3). vm_compute. easy. Qed.

(* This is a counterexample to deducing a response bound from a checked
   envelope/interface alone.  It does not assert that this arbitrary finish
   sequence realizes the stronger busy-period cumulative-service contract. *)
Definition lr_response_test : lr_local_input :=
  {| lr_arrival_upper := 1; lr_previous_upper := 3; lr_size_upper := 1 |}.
Example lr_envelope_check_does_not_supply_uniform_response :
  check_lr_obligation 1 (1#2) lr_response_test 5 = true /\
  (5 - lr_arrival_upper lr_response_test > inject_Z (lr_ceiling 1 (1#2) 1)).
Proof. split; vm_compute; reflexivity. Qed.

Print Assumptions lr_nonleast_chain_dominates_exact_recurrence.
Print Assumptions lr_translated_negative_clocks_accept.
Print Assumptions lr_envelope_check_does_not_supply_uniform_response.
