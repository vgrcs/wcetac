(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Qminmax Lqa Lists.List.
From WcetProof Require Import LRService LRCompletion LRUnitService LRUnitServiceTests
  LRDiscreteServiceTests LROwnerContinuation.
Import ListNotations.
Local Open Scope Q_scope.

Example partial_units_owner_continues :
  lr_owner_continuation test_size partial_units 0 1 0 [false].
Proof.
  intros t Hbase [r [Hin Hpending]]. simpl in Hin.
  destruct Hin as [<-|Hfalse]; [|contradiction].
  unfold unit_service; fold (unit_service partial_units).
  change (Qmax 0 (1*(t-0-0)) <= partial_units false t + 0).
  setoid_replace (1*(t-0-0)) with t by ring.
  unfold partial_units, test_size in *.
  destruct (Qlt_le_dec t 1); [lra|exfalso; lra].
Qed.

Example owner_contract_supplies_selected_prefix (credits : bool -> Q -> Q) :
  unit_accounting test_size credits [false; true] ->
  lr_owner_continuation test_size credits 2 1 1 [false; true] ->
  lr_pending_service 2 1 {| lr_busy_base := 1; lr_busy_work := 1 |}
    (unit_service credits [false; true]).
Proof.
  intros Ha Howner.
  apply (lr_owner_prefix_pending test_size credits 2 1
    {| lr_busy_base := 1; lr_busy_work := 1 |} [false] [true]);
    [exact Ha|reflexivity|exact Howner].
Qed.

Example late_literal_witness_is_not_owner_continuation :
  ~ lr_owner_continuation test_size (fun (_ : bool) => late_units) 2 1 1 [false].
Proof.
  intros H. assert (Hpending : exists r, In r [false] /\ late_units 4 < test_size r).
  { exists false; split; [simpl; auto|vm_compute; easy]. }
  specialize (H 4 ltac:(lra) Hpending). vm_compute in H. exact (H eq_refl).
Qed.

Example no_service_cannot_continue_while_pending :
  ~ lr_owner_continuation test_size (fun (_ : bool) (_ : Q) => 0) 2 1 1 [false].
Proof.
  intros H. assert (Hpending : exists r, In r [false] /\ 0 < test_size r).
  { exists false; split; [simpl; auto|vm_compute; easy]. }
  specialize (H 4 ltac:(lra) Hpending). vm_compute in H. exact (H eq_refl).
Qed.
Print Assumptions owner_contract_supplies_selected_prefix.
Print Assumptions late_literal_witness_is_not_owner_continuation.
