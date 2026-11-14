(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import String.
From WcetProof Require Import CollectingBudget CfgBudget CfgCertificateWireTests.
Example cfg_budget_rejects_oversize : cfg_check_budgeted_bytes (CollectingLimits 0 100)
 "x"%string ""%string ""%string=None.
Proof. reflexivity. Qed.
Example cfg_budget_structural_exact : cfg_work_within
 (CollectingLimits 100 (cfg_structural_size cfg_wire_fixture)) cfg_wire_fixture=true.
Proof. vm_compute; reflexivity. Qed.
Example cfg_budget_structural_insufficient : cfg_work_within (CollectingLimits 100 0) cfg_wire_fixture=false.
Proof. vm_compute; reflexivity. Qed.
