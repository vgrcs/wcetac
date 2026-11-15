(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Qminmax Qround Lqa ZArith.
From WcetProof Require Import LRService LRArithmetic LRDiscreteService LRPaperBusyBoundary.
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
