(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Qminmax Lqa.
From WcetProof Require Import LRService LRCompletion.
Local Open Scope Q_scope.

Definition pending_test_block : lr_busy_block :=
  {| lr_busy_base := 4; lr_busy_work := 3 |}.
Definition pending_test_service (t : Q) : Q := Qmax 0 (2 * (t - 4 - 1)).

Example pending_service_has_no_assumed_finish :
  lr_pending_service 1 2 pending_test_block pending_test_service.
Proof. intros t _ _. apply Qle_refl. Qed.

Example completion_predicate_reached_without_finish_field (completed : Q -> Prop) :
  (forall t, 3 <= pending_test_service t -> completed t) ->
  exists t, t <= 13#2 /\ completed t.
Proof.
  intros Hcomplete.
  assert (Ht : 0 <= (1:Q)) by lra.
  assert (Hr : 0 < (2:Q)) by lra.
  assert (Hw : 0 <= lr_busy_work pending_test_block) by (vm_compute; easy).
  destruct (lr_pending_service_completion_exists 1 2 pending_test_block
    pending_test_service completed Ht Hr Hw
    pending_service_has_no_assumed_finish Hcomplete) as [t [Htime Hdone]].
  exists t. split; [|exact Hdone].
  assert (Hdeadline : lr_busy_deadline 1 2 pending_test_block == 13#2)
    by reflexivity.
  rewrite Hdeadline in Htime. exact Htime.
Qed.

Example eternal_zero_service_cannot_satisfy_pending_contract :
  ~ lr_pending_service 1 2 pending_test_block (fun _ => 0).
Proof.
  intros H.
  pose proof (lr_pending_service_reaches_work 1 2 pending_test_block (fun _ => 0)
    ltac:(lra) ltac:(lra) ltac:(vm_compute; easy) H) as Hwork.
  vm_compute in Hwork. exact (Hwork eq_refl).
Qed.

Print Assumptions lr_pending_service_reaches_work.
Print Assumptions lr_pending_service_completion_exists.
Print Assumptions lr_pending_extended_completion_exists.
