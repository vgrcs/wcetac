(* SPDX-License-Identifier: BSD-3-Clause
   Decoding traversal-count witness rows and upper capacities. Semantic count
   validity and invariant checking are independent from this transport bound. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import Wire WireParserWork WireParserComposition
 CollectingCertificateWire Count.
Local Open Scope nat_scope.
Lemma read_z_list_contract input :
 parser_work_contract 4 4 input (read_list_work read_z_work input).
Proof.
 change (parser_work_contract (1+1+2) (1+3) input (read_list_work read_z_work input)).
 apply read_list_consumed_contract; [apply read_z_work_contract|apply read_z_work_consumes].
Qed.
Definition read_count_witness_work :=
 pbind_work (read_list_work (read_list_work read_z_work)) (fun rows =>
 pbind_work (read_list_work read_z_work) (fun upper =>
 preturn_work (CountWitness rows upper))).
Theorem read_count_witness_work_reference input :
 fst (read_count_witness_work input) = collecting_read_count_witness input.
Proof.
 unfold read_count_witness_work,collecting_read_count_witness,collecting_read_list.
 apply pbind_work_reference.
 - intros; apply read_list_work_reference; intros; apply read_list_work_reference; apply read_z_work_reference.
 - intros rows tokens; apply pbind_work_reference.
   + intros; apply read_list_work_reference; apply read_z_work_reference.
   + intros; apply preturn_work_reference.
Qed.
Theorem read_count_witness_work_contract input :
 parser_work_contract 10 14 input (read_count_witness_work input).
Proof.
 unfold read_count_witness_work.
 apply (pbind_work_contract _ _ _ _ 10 7 6).
 - change (parser_work_contract (4+4+2) (4+3) input (read_list_work (read_list_work read_z_work) input)).
   apply read_list_consumed_contract; [apply read_z_list_contract|].
   apply read_list_work_consumes; apply read_z_work_consumes.
 - intros rows tokens; apply (pbind_work_contract _ _ _ _ 10 4 1).
   + eapply parser_work_contract_weaken with (rate:=4) (overhead:=4); try lia.
     apply read_z_list_contract.
   + intros; eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia.
     apply preturn_work_contract.
Qed.
Theorem read_count_witness_work_bound input :
 snd (read_count_witness_work input) <= 10 * List.length input + 14.
Proof.
 pose proof (read_count_witness_work_contract input) as H.
 destruct (read_count_witness_work input) as [[[value rest]|] work];
 unfold parser_work_contract in H; cbn [fst snd] in *; nia.
Qed.
Print Assumptions read_count_witness_work_reference.
Print Assumptions read_count_witness_work_contract.
Print Assumptions read_count_witness_work_bound.
