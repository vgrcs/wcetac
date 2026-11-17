(* SPDX-License-Identifier: BSD-3-Clause
   Retain transport and finite-validation counters through all return paths. *)
From Stdlib Require Import Arith Lia.
From WcetProof Require Import ValidationWork.
Record consumer_work := ConsumerWork {
 consumer_documents : nat;
 consumer_decoding : nat;
 consumer_budget : nat;
 consumer_binding : nat;
 consumer_validation : validation_work
}.
Definition consumer_zero := ConsumerWork 0 0 0 0 validation_zero.
Definition consumer_add a b := ConsumerWork
 (consumer_documents a+consumer_documents b)
 (consumer_decoding a+consumer_decoding b)
 (consumer_budget a+consumer_budget b)
 (consumer_binding a+consumer_binding b)
 (validation_add(consumer_validation a)(consumer_validation b)).
Definition consumer_units w := consumer_documents w+consumer_decoding w+
 consumer_budget w+consumer_binding w+validation_units(consumer_validation w).
Definition consumer_charge {A} work (result:A*consumer_work) :=
 (fst result,consumer_add work(snd result)).
Lemma consumer_charge_reference A work (result:A*consumer_work) :
 fst(consumer_charge work result)=fst result.
Proof. reflexivity. Qed.
Lemma consumer_charge_units A work (result:A*consumer_work) :
 consumer_units(snd(consumer_charge work result))=consumer_units work+consumer_units(snd result).
Proof. unfold consumer_charge,consumer_units,consumer_add;cbn;unfold validation_units,validation_add;cbn;lia. Qed.
