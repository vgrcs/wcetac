(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Qminmax Qround Lqa ZArith Lia Lists.List.
From WcetProof Require Import LRService LRArithmetic LRUnitService LRDiscreteService LRPaperBusyBoundary.
Local Open Scope Q_scope.

Definition fractional_block : lr_busy_block :=
  {| lr_busy_base := 0; lr_busy_work := 1 |}.
Example fractional_deadline_rounded_outward :
  lr_busy_deadline (1#2) 1 fractional_block == 3#2 /\
  Qceiling (lr_busy_deadline (1#2) 1 fractional_block) = 2%Z.
Proof. vm_compute; split; reflexivity. Qed.

Example discrete_pending_excludes_zero_service :
  ~ lr_discrete_pending_service (1#2) 1 fractional_block (fun _ => 0).
Proof.
  intros H. pose proof (lr_discrete_reaches_work (1#2) 1 fractional_block
    (fun _ => 0) ltac:(vm_compute; easy) ltac:(vm_compute; easy)
    ltac:(vm_compute; easy) H) as Hwork.
  vm_compute in Hwork. exact (Hwork eq_refl).
Qed.

Definition late_units (t : Q) : Q := if Qlt_le_dec t 5 then 0 else 1.
Example late_service_matches_discrete_curve tick :
  late_units (inject_Z tick) == paper_provided tick.
Proof.
  unfold late_units, paper_provided.
  destruct (Qlt_le_dec (inject_Z tick) 5); destruct (Z.ltb tick 5) eqn:E;
    try reflexivity.
  - apply Z.ltb_ge in E. rewrite Zle_Qle in E. change (5 <= inject_Z tick) in E. lra.
  - apply Z.ltb_lt in E. rewrite Zlt_Qlt in E. change (inject_Z tick < 5) in E. lra.
Qed.
Example literal_witness_rejected_by_pending_contract :
  ~ lr_discrete_pending_service 2 1
    {| lr_busy_base := 1; lr_busy_work := 1 |} late_units.
Proof.
  intros H. pose proof (lr_discrete_reaches_work 2 1
    {| lr_busy_base := 1; lr_busy_work := 1 |} late_units
    ltac:(lra) ltac:(lra) ltac:(simpl; lra) H) as Hwork.
  vm_compute in Hwork. exact (Hwork eq_refl).
Qed.
Print Assumptions literal_witness_rejected_by_pending_contract.

(* The one-unit witness finishes at boundary 2, after cycle 1, not at
   the beginning of that cycle. No service at fractional times is required. *)
Definition cycle_unit (r : unit) (t : Q) : Q :=
  if Qlt_le_dec t 2 then 0 else 1.
Example cycle_unit_continuation :
  lr_cycle_owner_service (fun _ : unit => 1) cycle_unit 1 1 0 (tt :: nil).
Proof.
  intros cycle Hcycle [r [Hin Hpending]].
  destruct Hin as [<-|Hfalse]; [|contradiction].
  unfold cycle_unit in Hpending |- *.
  destruct (Qlt_le_dec (inject_Z (cycle+1)) 2) as [Hbefore|Hafter].
  - assert (Hq : inject_Z (cycle+1) < inject_Z 2) by exact Hbefore.
    rewrite <- Zlt_Qlt in Hq.
    assert (cycle = 0)%Z by lia. subst cycle. vm_compute; easy.
  - exfalso; lra.
Qed.
Example cycle_unit_completion_boundary :
  cycle_unit tt 1 == 0 /\ cycle_unit tt 2 == 1.
Proof. vm_compute; split; reflexivity. Qed.

Example cycle_owner_rejects_late_literal_witness :
  ~ lr_cycle_owner_service (fun _ : unit => 1)
      (fun _ => late_units) 2 1 1 (tt :: nil).
Proof.
  intros H.
  apply literal_witness_rejected_by_pending_contract.
  assert (Ha : unit_accounting (fun _ : unit => 1)
      (fun _ => late_units) ((tt :: nil) ++ nil)).
  { intros r t Hin. unfold late_units.
    destruct (Qlt_le_dec t 5); split; lra. }
  pose proof (lr_cycle_owner_prefix_pending (fun _ : unit => 1)
    (fun _ => late_units) 2 1 1
    {| lr_busy_base := 1; lr_busy_work := 1 |}
    (tt :: nil) nil ltac:(lra) ltac:(lra) ltac:(reflexivity)
    ltac:(reflexivity) Ha H) as Hp.
  intros tick Hbase Hpending.
  change (late_units (inject_Z tick) < 1) in Hpending.
  specialize (Hp tick Hbase).
  change (Qmax 0 (1 * (inject_Z tick - 1 - 2)) <= late_units (inject_Z tick)).
  change (late_units (inject_Z tick) + 0 < 1 ->
    Qmax 0 (1 * (inject_Z tick - 1 - 2)) <= late_units (inject_Z tick) + 0) in Hp.
  specialize (Hp ltac:(lra)); lra.
Qed.
Print Assumptions cycle_owner_rejects_late_literal_witness.
