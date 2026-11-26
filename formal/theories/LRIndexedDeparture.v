(* SPDX-License-Identifier: BSD-3-Clause
   The indexed contract covers the resource's recorded departure, not just
   the existential witness returned by the completion theorem. *)
From Stdlib Require Import List QArith Lqa.
From WcetProof Require Import LRArithmetic LRService LRCompletion LRUnitService
 LRSemantics LRIndexedPendingStep LRStreamRecurrence.
Import ListNotations.
Local Open Scope Q_scope.

Theorem indexed_contract_departure_step theta rho state earlier selected later
 size delivered departure finish :
 indexed_pending_contract theta rho state earlier selected later size delivered departure ->
 departure selected finish ->
 lr_service_step theta rho (LRServiceRequest (size selected)) state
 (indexed_request_after rho state (size selected) finish).
Proof.
 intros Hcontract Hdeparture.
 pose proof (indexed_contract_all_departures_bounded _ _ _ _ _ _ _ _ _ _
 Hcontract Hdeparture) as Hbound.
 destruct Hcontract as [Ht Hr Hw Hsize Hwork Ha Hfifo Hservice Hd Hu Hc].
 unfold indexed_request_after.
 eapply lr_service_request_step with (finish:=finish) (lastFinish:=finish)
 (served:=unit_service delivered (earlier++selected::later));
 try assumption; try apply Qle_refl.
 - eapply lr_pending_service_completed_horizon; [exact Hr| | |exact Hservice].
   + apply lr_busy_extend_nonnegative; assumption.
   + rewrite lr_busy_extend_deadline; exact Hbound.
 - intros time Hthreshold. rewrite Hwork in Hthreshold.
   pose proof (unit_prefix_threshold size delivered earlier selected later time
     Ha Hfifo Hthreshold) as Hfull.
   destruct (Hd time Hfull) as [other [Hother Htime]].
   pose proof (Hu finish other Hdeparture Hother); lra.
Qed.
Print Assumptions indexed_contract_departure_step.
