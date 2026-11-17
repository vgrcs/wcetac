(* SPDX-License-Identifier: BSD-3-Clause
   Pipeline slot/core transport only. No scheduling or invariant accounting. *)
From Stdlib Require Import List ZArith Arith Lia.
From WcetProof Require Import Wire WireParserWork WireParserComposition
 WirePipelineFieldsWork WireCfgValueWork WireScalarWork CollectingCertificateWire CollectingFinite MachineRoundCore.
Local Open Scope nat_scope.
Definition read_slot_work : work_parser collecting_finite_slot := fun input =>
 match input with
 | nil => (None,1)
 | tag::rest =>
   if Z.eqb tag 0 then (Some(CollectingFiniteReusable RoundReady,rest),2)
   else if Z.eqb tag 1 then (Some(CollectingFiniteReusable RoundOldDone,rest),2)
   else if Z.eqb tag 2 then
     let task := read_task_work rest in
     (option_map (fun result => (CollectingFiniteActive (fst result),snd result)) (fst task),
      2 + snd task)
   else (None,2)
 end.
Theorem read_slot_work_reference input :
 fst (read_slot_work input) = collecting_read_slot input.
Proof.
 destruct input as [|tag rest]; [reflexivity|].
 unfold read_slot_work,collecting_read_slot,pbind,read_z,preturn.
 destruct (Z.eqb tag 0); [reflexivity|].
 destruct (Z.eqb tag 1); [reflexivity|].
 destruct (Z.eqb tag 2); [|reflexivity].
 cbn [fst]; rewrite read_task_work_reference.
 destruct (collecting_read_task rest) as [[task last]|]; reflexivity.
Qed.
Theorem read_slot_work_contract input :
 parser_work_contract 36 66 input (read_slot_work input).
Proof.
 destruct input as [|tag rest]; [unfold parser_work_contract,read_slot_work; simpl; lia|].
 unfold read_slot_work.
 destruct (Z.eqb tag 0); [unfold parser_work_contract; cbn [fst snd List.length]; intuition lia|].
 destruct (Z.eqb tag 1); [unfold parser_work_contract; cbn [fst snd List.length]; intuition lia|].
 destruct (Z.eqb tag 2); [|unfold parser_work_contract; cbn [fst snd List.length]; lia].
 pose proof (read_task_work_contract rest) as H.
 destruct (read_task_work rest) as [[[task last]|] work];
 unfold parser_work_contract in H |- *; cbn [fst snd option_map List.length] in *; intuition nia.
Qed.
Theorem read_slot_work_consumes : parser_consumes read_slot_work.
Proof.
 intros input value rest H; destruct input as [|tag tail]; [discriminate|].
 unfold read_slot_work in H.
 destruct (Z.eqb tag 0); [inversion H; subst; cbn [List.length]; lia|].
 destruct (Z.eqb tag 1); [inversion H; subst; cbn [List.length]; lia|].
 destruct (Z.eqb tag 2); [|discriminate].
 pose proof (read_task_work_contract tail) as B.
 destruct (read_task_work tail) as [[[task last]|] work]; [|discriminate].
 inversion H; subst; unfold parser_work_contract in B; cbn [fst snd List.length] in *; lia.
Qed.
Print Assumptions read_slot_work_reference.
Print Assumptions read_slot_work_contract.
Print Assumptions read_slot_work_consumes.

Definition read_core_tail_work registers :=
 pbind_work read_z_work (fun pc =>
 pbind_work read_slot_work (fun first =>
 pbind_work read_slot_work (fun second =>
 pbind_work read_slot_work (fun third =>
 pbind_work read_nat_work (fun issue =>
 pbind_work read_nat_work (fun request =>
 pbind_work (read_list_work read_cache_entry_work) (fun cache =>
 preturn_work (CollectingFiniteCore registers pc (CollectingFiniteSlots first second third) issue request cache)))))))).
Definition read_core_work := pbind_work (read_list_work read_interval_work) read_core_tail_work.
Theorem read_core_work_reference input : fst (read_core_work input) = collecting_read_core input.
Proof.
 unfold read_core_work,read_core_tail_work,collecting_read_core,collecting_read_list.
 apply pbind_work_reference.
 { intros; apply read_list_work_reference; apply read_interval_work_reference. }
 intros registers tokens0.
 apply pbind_work_reference; [apply read_z_work_reference|].
 intros pc tokens1.
 apply pbind_work_reference; [apply read_slot_work_reference|].
 intros first tokens2.
 apply pbind_work_reference; [apply read_slot_work_reference|].
 intros second tokens3.
 apply pbind_work_reference; [apply read_slot_work_reference|].
 intros third tokens4.
 apply pbind_work_reference; [apply read_nat_work_reference|].
 intros issue tokens5.
 apply pbind_work_reference; [apply read_nat_work_reference|].
 intros request tokens6.
 apply pbind_work_reference; [intros; apply read_list_work_reference; apply read_cache_entry_work_reference|].
 intros cache tokens7.
 apply preturn_work_reference.
Qed.
Lemma read_core_tail_work_contract registers input : parser_work_contract 36 217 input (read_core_tail_work registers input).
Proof.
 unfold read_core_tail_work.
 apply (pbind_work_contract _ _ _ _ 36 1 215).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_z_work_contract. }
 intros pc tokens0.
 apply (pbind_work_contract _ _ _ _ 36 66 148).
 { apply read_slot_work_contract. }
 intros first tokens1.
 apply (pbind_work_contract _ _ _ _ 36 66 81).
 { apply read_slot_work_contract. }
 intros second tokens2.
 apply (pbind_work_contract _ _ _ _ 36 66 14).
 { apply read_slot_work_contract. }
 intros third tokens3.
 apply (pbind_work_contract _ _ _ _ 36 1 12).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_nat_work_contract. }
 intros issue tokens4.
 apply (pbind_work_contract _ _ _ _ 36 1 10).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_nat_work_contract. }
 intros request tokens5.
 apply (pbind_work_contract _ _ _ _ 36 8 1).
 { eapply parser_work_contract_weaken with (rate:=8) (overhead:=8); try lia; apply read_cache_list_work_contract. }
 intros cache tokens6.
 eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Theorem read_core_work_contract input : parser_work_contract 36 226 input (read_core_work input).
Proof.
 unfold read_core_work; apply (pbind_work_contract _ _ _ _ 36 8 217).
 - eapply parser_work_contract_weaken with (rate:=8) (overhead:=8); try lia; apply read_operand_list_work_contract.
 - apply read_core_tail_work_contract.
Qed.
Theorem read_core_work_consumes : parser_consumes read_core_work.
Proof.
 intros input value rest H; unfold read_core_work,pbind_work in H.
 destruct (read_list_work read_interval_work input) as [[[regs tail]|] work] eqn:E; [|discriminate].
 pose proof (read_list_work_consumes _ read_interval_work read_interval_work_consumes input regs tail
   ltac:(now rewrite E)) as Hfirst.
 cbn [fst snd] in H.
 pose proof (read_core_tail_work_contract regs tail) as B.
 destruct (read_core_tail_work regs tail) as [[[core last]|] work']; [|discriminate].
 inversion H; subst; unfold parser_work_contract in B; cbn [fst snd] in *; lia.
Qed.
Print Assumptions read_core_work_reference.
Print Assumptions read_core_work_contract.
Print Assumptions read_core_work_consumes.
