(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List Arith Lia QArith Lqa.
From WcetProof Require Import LRPendingEvents LRPendingOwnership LRUnitService LRGlobalAccounting
 MachineLROwnerAccounting.
Import ListNotations.
Local Open Scope Q_scope.
Definition owner_test_size (_:nat) := 1%Q.
Definition owner_test_credit (id:nat) (_:Q) := if Nat.leb id 7 then 1%Q else 0%Q.
Lemma owner_test_accounting : indexed_global_accounting owner_test_size owner_test_credit.
Proof. intros id time; unfold owner_test_credit,owner_test_size; destruct (Nat.leb id 7); split; lra. Qed.
Lemma owner_test_fifo : indexed_global_fifo owner_test_size owner_test_credit.
Proof.
 intros older younger time Horder Hpending.
 unfold owner_test_credit,owner_test_size in *.
 destruct (Nat.leb younger 7) eqn:Hy; [|reflexivity].
 apply Nat.leb_le in Hy.
 assert (Ho:Nat.leb older 7=true) by (apply Nat.leb_le; lia).
 rewrite Ho in Hpending; lra.
Qed.
Definition owner_test_first := LRPendingRequest 7 0 0 1.
Definition owner_test_second := LRPendingRequest 8 0 0 1.
Example identical_payload_owner_keeps_fifo :
 unit_accounting owner_test_size owner_test_credit [7%nat;8%nat] /\
 unit_fifo owner_test_size owner_test_credit [7%nat;8%nat].
Proof.
 exact (pending_period_global_accounting 1 [owner_test_first;owner_test_second]
 (LRPendingPeriod owner_test_first [owner_test_second]) 7 owner_test_size owner_test_credit
 eq_refl ltac:(vm_compute; auto) owner_test_accounting owner_test_fifo).
Qed.
Example reversing_owner_order_breaks_fifo :
 ~unit_fifo owner_test_size owner_test_credit [8%nat;7%nat].
Proof.
 intro H. specialize (H [] 8%nat [7%nat] 0 eq_refl ltac:(vm_compute; reflexivity) 7%nat (or_introl eq_refl)).
 vm_compute in H; discriminate.
Qed.
Example reused_identity_fails_fresh_append :
 map lr_pending_id [owner_test_first;owner_test_first]<>seq 7 2.
Proof. discriminate. Qed.
Print Assumptions identical_payload_owner_keeps_fifo.
Print Assumptions reversing_owner_order_breaks_fifo.
