(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Qminmax Lqa Lists.List Bool.
From WcetProof Require Import LRArithmetic LRService LRCompletion LRUnitService.
Import ListNotations.
Local Open Scope Q_scope.

Definition test_size (_ : bool) : Q := 1.
Definition partial_units (_ : bool) (t : Q) : Q :=
  if Qlt_le_dec t 1 then Qmax 0 t else 1.

Example partial_service_before_completion :
  partial_units false (1#2) == 1#2 /\ partial_units false (1#2) < 1.
Proof. vm_compute; split; easy. Qed.

Lemma partial_accounting : unit_accounting test_size partial_units [false].
Proof.
  intros r t _. unfold partial_units, test_size.
  destruct (Qlt_le_dec t 1); [|lra].
  destruct (Qlt_le_dec t 0).
  - rewrite Q.max_l by lra. lra.
  - rewrite Q.max_r by lra. lra.
Qed.
Lemma partial_fifo : unit_fifo test_size partial_units [false].
Proof.
  intros before r after t Hsplit _ younger Hin.
  destruct before as [|first rest].
  - simpl in Hsplit. inversion Hsplit; subst. contradiction.
  - simpl in Hsplit. inversion Hsplit.
    destruct rest; discriminate.
Qed.
Lemma partial_pending :
  lr_pending_service 0 1 {| lr_busy_base := 0; lr_busy_work := 1 |}
    (unit_service partial_units [false]).
Proof.
  intros t Hbase Hpending. simpl in *.
  unfold partial_units in *. destruct (Qlt_le_dec t 1).
  - setoid_replace (1 * (t - 0 - 0)) with t by ring. lra.
  - exfalso; lra.
Qed.

Example actual_departure_derived :
  exists f, f == 1 /\ f <= 1.
Proof.
  assert (H : exists f, (fun (_ : bool) f => f == 1) false f /\
    f <= 0 + 0 + unit_work test_size ([] ++ [false]) / 1).
  { eapply (unit_lr_completion test_size partial_units [] false [] 0 1 0 (fun (_ : bool) f => f == 1)).
    - lra.
    - lra.
    - simpl; unfold test_size; lra.
    - exact partial_accounting.
    - exact partial_fifo.
    - exact partial_pending.
    - intros t Hfull. exists 1. split; [reflexivity|].
      unfold partial_units, test_size in Hfull.
      destruct (Qlt_le_dec t 1); [|lra].
      destruct (Qlt_le_dec t 0).
      + rewrite Q.max_l in Hfull by lra. exfalso; lra.
      + rewrite Q.max_r in Hfull by lra. exfalso; lra. }
  destruct H as [f [Hf Htime]]. exists f; split; [exact Hf|].
  simpl in Htime. unfold test_size in Htime. lra.
Qed.

Definition reordered_units (r : bool) (_ : Q) : Q := if r then 1 else 0.
Example unrelated_younger_service_is_not_completion :
  unit_work test_size [false] <= unit_service reordered_units [false; true] 1 /\
  reordered_units false 1 < test_size false.
Proof. vm_compute; split; easy. Qed.
Example reordered_service_violates_fifo :
  ~ unit_fifo test_size reordered_units [false; true].
Proof.
  intros H. specialize (H [] false [true] 1 eq_refl ltac:(vm_compute; easy)
    true (or_introl eq_refl)). vm_compute in H. discriminate.
Qed.
Print Assumptions actual_departure_derived.
Print Assumptions reordered_service_violates_fifo.
