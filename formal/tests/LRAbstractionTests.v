(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import QArith List Lqa.
From WcetProof Require Import LRService LRStateDomain LRSemantics LRAbstraction
  LRSemanticsTests.
Import ListNotations.
Local Open Scope Q_scope.

Example actual_packet_service_has_abstract_successor :
  lr_embedding_gamma 1 1
    (lr_abstract_event 1 1 (LRServiceRequest 1) (lr_pair_principal (0, 0)))
    lr_test_after_request.
Proof.
  eapply lr_embedding_step_sound; [lra|lra|apply lr_embedding_initial|].
  exact lr_request_transition_from_service_amount.
Qed.
Example two_event_service_history_has_collecting_coverage :
  lr_embedding_gamma 1 1
    (lr_abstract_run 1 1 [LRServiceRequest 1; LRServiceIdle] (lr_pair_principal (0, 0)))
    lr_test_after_idle.
Proof. apply lr_embedding_initial_run_sound; [lra|lra|exact lr_service_run_two_events]. Qed.
Example nonleast_clock_and_envelope_remain_sound :
  lr_embedding_gamma 1 1
    (lr_abstract_event 1 1 (LRServiceRequest 1) (lr_pair_principal (4, 4)))
    lr_test_after_request.
Proof.
  eapply lr_embedding_step_sound; [lra|lra| |exact lr_request_transition_from_service_amount].
  apply lr_embedding_gamma_principal. unfold lr_pair_le, lr_service_observation.
  change (0 <= 4 /\ 0 <= 4). split; lra.
Qed.
Example rounded_diagonal_bound_follows_from_actual_service :
  lr_embedding_gamma 1 1 (lr_pair_principal (2, 2)) lr_test_after_request.
Proof.
  exact (lr_embedding_rounded_request 1 1 1 1 0 lr_test_initial lr_test_after_request
    ltac:(lra) ltac:(lra) ltac:(lra) (lr_embedding_initial 1 1)
    lr_request_transition_from_service_amount).
Qed.

(* This nonleast invariant abstracts away elapsed time entirely.  Arbitrarily
   many idle rounds are covered; no execution-count/termination result follows
   merely from this invariant being closed. *)
Definition lr_test_envelope_invariant (upper : Q) : lr_pair_domain.
Proof.
  refine {| lr_pair_member := fun p => snd p <= upper |}.
  intros p q [_ H] Hq. eapply Qle_trans; eauto.
Defined.
Lemma lr_test_idle_envelope_closed upper :
  lr_pair_included
    (lr_abstract_event 1 1 LRServiceIdle (lr_test_envelope_invariant upper))
    (lr_test_envelope_invariant upper).
Proof.
  intros p Hp. apply lr_pair_lift_member in Hp.
  destruct Hp as [q [Hq [_ Hv]]]. simpl in Hv. change (snd q <= upper) in Hq.
  change (snd p <= upper). lra.
Qed.
Example nonleast_inductive_invariant_covers_all_idle_prefixes :
  forall s,
  lr_embedding_reachable 1 1 (fun t => t = lr_service_initial 1)
    (fun e => e = LRServiceIdle) s ->
  lr_embedding_gamma 1 1 (lr_test_envelope_invariant 1) s.
Proof.
  apply lr_embedding_fixpoint_sound; [lra|lra|].
  apply lr_pair_join_least. intros b [->|[e [-> ->]]].
  - apply lr_embedding_adjunction. intros s ->. apply lr_embedding_gamma_member.
    change (lr_service_envelope 1 1 (lr_service_initial 1) <= 1).
    rewrite (proj2 (lr_service_initial_observation 1 1)). lra.
  - apply lr_test_idle_envelope_closed.
Qed.

Print Assumptions actual_packet_service_has_abstract_successor.
Print Assumptions nonleast_inductive_invariant_covers_all_idle_prefixes.
