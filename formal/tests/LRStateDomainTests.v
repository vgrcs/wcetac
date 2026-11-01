(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import QArith Qminmax List Lqa.
From WcetProof Require Import LRArithmetic LRStateDomain.
Import ListNotations.
Local Open Scope Q_scope.

Example collecting_join_keeps_clock_envelope_correlation :
  ~ lr_pair_member (lr_pair_collect [(1, 10); (4, 4)]) (4, 10).
Proof.
  rewrite lr_pair_collect_member. intros [p [[<- | [<- | H]] Hp]];
    try contradiction; unfold lr_pair_le in Hp; simpl in Hp; lra.
Qed.
Example collecting_join_keeps_early_clock_late_envelope :
  lr_pair_member (lr_pair_collect [(1, 10); (4, 4)]) (1, 10).
Proof.
  apply lr_pair_collect_member. exists (1, 10). split; [simpl; auto|apply lr_pair_le_refl].
Qed.
Example larger_elapsed_clock_does_not_cover_other_envelope :
  ~ lr_pair_le (1, 10) (4, 4).
Proof. unfold lr_pair_le. simpl. lra. Qed.
Example selecting_elapsed_maximum_can_lose_future_bound :
  ~ lr_pair_le (lr_pair_request 0 1 1 (1, 10))
               (lr_pair_request 0 1 1 (4, 4)).
Proof. vm_compute. intuition discriminate. Qed.
Example request_maps_each_collecting_alternative :
  lr_pair_equiv
    (lr_pair_lift (lr_pair_request 0 1 1) (lr_pair_collect [(1, 10); (4, 4)]))
    (lr_pair_collect (map (lr_pair_request 0 1 1) [(1, 10); (4, 4)])).
Proof.
  apply lr_pair_lift_collect. intros x y H.
  apply lr_pair_request_monotone; [lra|exact H].
Qed.
Example delayed_envelope_is_preserved_through_idle :
  lr_pair_le (1, 10) (lr_pair_idle (1, 10)).
Proof. unfold lr_pair_le, lr_pair_idle. simpl. split; lra. Qed.
Example diagonal_enlargement_is_sound :
  lr_pair_included (lr_pair_collect [(1, 10); (4, 4)]) (lr_pair_principal (10, 10)).
Proof.
  intros q Hq. apply lr_pair_collect_member in Hq.
  destruct Hq as [p [[<- | [<- | H]] Hq]]; try contradiction.
  - eapply lr_pair_le_trans; [exact Hq|]. unfold lr_pair_le; simpl; split; lra.
  - eapply lr_pair_le_trans; [exact Hq|]. unfold lr_pair_le; simpl; split; lra.
Qed.
Example rational_service_increment_rounds_outward :
  lr_pair_le (lr_pair_request (1#2) 2 1 (3, 5)) (6, 6).
Proof. vm_compute. split; discriminate. Qed.
Example no_earlier_envelope_reset_at_boundary :
  ~ lr_pair_le (3, 5) (3, 3).
Proof. unfold lr_pair_le. simpl. lra. Qed.
Example empty_collecting_domain_has_no_clock :
  forall p, ~ lr_pair_member (lr_pair_collect []) p.
Proof. intros p H. apply lr_pair_collect_member in H. firstorder. Qed.
Example changing_clock_origin_preserves_request_observation :
  lr_pair_le
    (lr_pair_request (1#2) 2 1 (lr_pair_shift (-10) (3, 5)))
    (lr_pair_shift (-10) (lr_pair_request (1#2) 2 1 (3, 5))).
Proof. apply lr_pair_request_shift. Qed.

Print Assumptions lr_pair_adjunction.
Print Assumptions lr_pair_alpha_best.
Print Assumptions lr_pair_lift_collect.
Print Assumptions lr_pair_request_rounded.
