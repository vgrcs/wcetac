(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Arith Lia QArith.
From WcetProof Require Import LRService LRHistory LRDiscreteService
  RoundRobinResource RoundRobinFIFO RoundRobinOwnerService
  RoundRobinOwnerArrival RoundRobinOwnerIdentity.
Import ListNotations.
Local Open Scope nat_scope.

Definition bridge_period := LRHistoryPeriod (rr_qnat 0)
  (map rr_unit_history_request [0;2;4]).
Example bridge_period_is_virtual : lr_virtual_busy_period (1/rr_qnat 2)%Q bridge_period.
Proof.
  change (lr_virtual_busy_period (1/rr_qnat 2)
    (lr_period_add (lr_period_add (lr_period_start (rr_unit_history_request 0))
      (rr_unit_history_request 2)) (rr_unit_history_request 4))).
  apply LRBusyExtend; [apply LRBusyExtend; [constructor|reflexivity]|reflexivity].
Qed.
Example arrivals_derived_from_virtual_period : rr_owner_arrivals 2 0 [0;2;4].
Proof. apply computed_unit_owner_arrivals; [lia|exact bridge_period_is_virtual]. Qed.
Example request_id_selects_its_own_completion :
  (rr_identity_credit ([(42,2);(7,4)]%nat) 42%nat 3 == 1)%Q /\
  (rr_identity_credit ([(42,2);(7,4)]%nat) 7%nat 3 == 0)%Q.
Proof. vm_compute; split; reflexivity. Qed.
Example missing_request_receives_no_credit :
  (rr_identity_credit ([(42,2);(7,4)]%nat) 99%nat 20 == 0)%Q.
Proof. vm_compute; reflexivity. Qed.
Example duplicate_identity_not_admitted : ~ NoDup [42;42].
Proof. intros H; inversion H; subst; simpl in *; intuition. Qed.
Example identified_owner_contract others :
  exists finishes final,
    rr_fifo [(0,1);(2,1);(4,1)] others 0 1 [0;1] = Some (finishes,final) /\
    lr_cycle_owner_service (fun _ : nat => 1%Q)
      (rr_identity_credit (combine [42;7;99] finishes))
      (rr_qnat 1) (1/rr_qnat 2)%Q 0%Z [42;7;99].
Proof.
  apply (rr_unit_owner_identified_contract [42;7;99] [0;2;4] 0 others 0 1 [0;1]).
  - repeat constructor; simpl; intuition discriminate.
  - reflexivity.
  - repeat constructor; simpl; intuition discriminate.
  - simpl; auto.
  - lia.
  - exact arrivals_derived_from_virtual_period.
Qed.
Print Assumptions arrivals_derived_from_virtual_period.
Print Assumptions identified_owner_contract.
