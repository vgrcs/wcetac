(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List QArith.
From WcetProof Require Import Flow FlowArray FlowCheckWork FlowConversionWorkTests.
Import ListNotations.
Open Scope Q_scope.
Example measured_lp_fractional_valid :
 fst(flow_complete_check_work conversion_graph conversion_fractional)=FlowCheckedValid.
Proof. vm_compute;reflexivity. Qed.
Example measured_lp_complete_units :
 flow_check_units(snd(flow_complete_check_work conversion_graph conversion_fractional))=152%nat.
Proof. vm_compute;reflexivity. Qed.
Example measured_lp_missing_dimension :
 fst(flow_complete_check_work conversion_graph conversion_missing_potential)=FlowCheckedInvalid /\
 flow_check_units(snd(flow_complete_check_work conversion_graph conversion_missing_potential))=27%nat.
Proof. vm_compute;auto. Qed.
Definition measured_lp_duplicate := FlowWitness [0%nat;0%nat;2%nat]
 [1#2;1#2;1#2] [3;2;0] [0;0;0] [0;0;0] 3.
Example measured_lp_duplicate_rejected_after_scan :
 fst(flow_complete_check_work conversion_graph measured_lp_duplicate)=FlowCheckedInvalid /\
 flow_check_units(snd(flow_complete_check_work conversion_graph measured_lp_duplicate))=152%nat.
Proof. vm_compute;auto. Qed.
Example measured_lp_preserves_every_verdict graph witness :
 flow_complete_check graph witness=check_flow_indexed graph witness.
Proof. apply flow_complete_check_refines. Qed.
