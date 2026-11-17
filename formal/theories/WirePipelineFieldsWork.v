(* SPDX-License-Identifier: BSD-3-Clause
   Pipeline field transport accounting, independent of semantic admission,
   scheduling and invariant validation. Arithmetic bit costs are separate. *)
From Stdlib Require Import List ZArith Arith Lia.
From WcetProof Require Import Wire WireParserWork WireParserComposition WireScalarWork
 WireCfgCountWork WireCfgValueWork WireCfgTagsWork CollectingCertificateWire
 NumericInputWire RegisterIdentity MachineRoundCore MachineRetirement CollectingFinite.
Local Open Scope nat_scope.
Definition read_cache_entry_work := pbind_work read_z_work (fun address =>
 pbind_work read_nat_work (fun age => preturn_work (address,age))).
Definition read_result_work := pbind_work read_register_work (fun name =>
 pbind_work read_interval_work (fun value => preturn_work (name,value))).
Definition phase_classify (tag:Z) := match tag with
 | 0%Z=>Some RoundMissFI | 1%Z=>Some RoundDI
 | 2%Z=>Some RoundEX | 3%Z=>Some RoundMEM | _=>None end.
Definition read_phase_work := read_tag_work phase_classify.
Theorem read_cache_entry_work_reference input :
 fst (read_cache_entry_work input) = collecting_read_cache_entry input.
Proof.
 unfold read_cache_entry_work,collecting_read_cache_entry.
 apply pbind_work_reference; [apply read_z_work_reference|].
 intros; apply pbind_work_reference; [apply read_nat_work_reference|].
 intros; apply preturn_work_reference.
Qed.
Theorem read_result_work_reference input :
 fst (read_result_work input) = collecting_read_result input.
Proof.
 unfold read_result_work,collecting_read_result.
 apply pbind_work_reference; [apply read_register_work_reference|].
 intros; apply pbind_work_reference; [apply read_interval_work_reference|].
 intros; apply preturn_work_reference.
Qed.
Theorem read_phase_work_reference input :
 fst (read_phase_work input) = collecting_read_phase input.
Proof.
 destruct input as [|tag rest]; [reflexivity|].
 unfold read_phase_work,read_tag_work,phase_classify,collecting_read_phase,pbind,read_z.
 destruct tag as [|p|p]; [reflexivity| |reflexivity].
 destruct p as [p|p|]; [destruct p|destruct p|]; reflexivity.
Qed.
Theorem read_cache_entry_work_contract input :
 parser_work_contract 1 5 input (read_cache_entry_work input).
Proof.
 unfold read_cache_entry_work; apply (pbind_work_contract _ _ _ _ 1 1 3); [apply read_z_work_contract|].
 intros; apply (pbind_work_contract _ _ _ _ 1 1 1); [apply read_nat_work_contract|].
 intros; eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Theorem read_result_work_contract input :
 parser_work_contract 1 33 input (read_result_work input).
Proof.
 unfold read_result_work; apply (pbind_work_contract _ _ _ _ 1 25 7).
 - eapply parser_work_contract_weaken with (rate:=0) (overhead:=25); try lia; apply read_register_work_contract.
 - intros; apply (pbind_work_contract _ _ _ _ 1 5 1); [apply read_interval_work_contract|].
   intros; eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Theorem read_cache_entry_work_consumes : parser_consumes read_cache_entry_work.
Proof.
 intros input value rest H; rewrite read_cache_entry_work_reference in H.
 unfold collecting_read_cache_entry,read_nat,pbind,read_z,preturn in H.
 destruct input as [|address [|age tail]]; try discriminate.
 destruct (Z.leb 0 age); inversion H; subst; cbn [List.length]; lia.
Qed.
Theorem read_result_work_consumes : parser_consumes read_result_work.
Proof.
 intros input value rest H; rewrite read_result_work_reference in H.
 unfold collecting_read_result,numeric_read_register,collecting_read_interval,pbind,read_z,preturn in H.
 destruct input as [|tag tail]; [discriminate|].
 destruct (find (fun name=>Z.eqb tag (Z.of_nat(register_tag name))) numeric_register_table); [|discriminate].
 destruct tail as [|lower [|upper tail]]; try discriminate.
 inversion H; subst; cbn [List.length]; lia.
Qed.
Theorem read_cache_list_work_contract input :
 parser_work_contract 8 8 input (read_list_work read_cache_entry_work input).
Proof.
 change (parser_work_contract (1+5+2) (5+3) input (read_list_work read_cache_entry_work input)).
 apply read_list_consumed_contract; [apply read_cache_entry_work_contract|apply read_cache_entry_work_consumes].
Qed.
Theorem read_result_list_work_contract input :
 parser_work_contract 36 36 input (read_list_work read_result_work input).
Proof.
 change (parser_work_contract (1+33+2) (33+3) input (read_list_work read_result_work input)).
 apply read_list_consumed_contract; [apply read_result_work_contract|apply read_result_work_consumes].
Qed.
Print Assumptions read_cache_entry_work_reference.
Print Assumptions read_result_work_reference.
Print Assumptions read_phase_work_reference.
Print Assumptions read_cache_entry_work_contract.
Print Assumptions read_result_work_contract.
Print Assumptions read_cache_list_work_contract.
Print Assumptions read_result_list_work_contract.

Lemma read_operand_list_work_contract input :
 parser_work_contract 8 8 input (read_list_work read_interval_work input).
Proof.
 change (parser_work_contract (1+5+2) (5+3) input (read_list_work read_interval_work input)).
 apply read_list_consumed_contract; [apply read_interval_work_contract|apply read_interval_work_consumes].
Qed.
Definition read_task_tail_work serial :=
 pbind_work read_z_work (fun address =>
 pbind_work read_z_work (fun pc =>
 pbind_work read_phase_work (fun phase =>
 pbind_work (read_list_work read_interval_work) (fun operands =>
 pbind_work (read_list_work read_result_work) (fun results =>
 pbind_work (read_list_work read_cache_entry_work) (fun cache =>
 preturn_work (CollectingFiniteTask (InstructionOccurrence serial address) pc phase operands results cache))))))).
Definition read_task_work := pbind_work read_nat_work read_task_tail_work.
Theorem read_task_work_reference input : fst (read_task_work input) = collecting_read_task input.
Proof.
 unfold read_task_work,read_task_tail_work,collecting_read_task,collecting_read_list.
 apply pbind_work_reference; [apply read_nat_work_reference|].
 intros serial tokens0.
 apply pbind_work_reference; [apply read_z_work_reference|].
 intros address tokens1.
 apply pbind_work_reference; [apply read_z_work_reference|].
 intros pc tokens2.
 apply pbind_work_reference; [apply read_phase_work_reference|].
 intros phase tokens3.
 apply pbind_work_reference; [intros; apply read_list_work_reference; apply read_interval_work_reference|].
 intros operands tokens4.
 apply pbind_work_reference; [intros; apply read_list_work_reference; apply read_result_work_reference|].
 intros results tokens5.
 apply pbind_work_reference; [intros; apply read_list_work_reference; apply read_cache_entry_work_reference|].
 intros cache tokens6.
 apply preturn_work_reference.
Qed.
Lemma read_task_tail_work_contract serial input : parser_work_contract 36 62 input (read_task_tail_work serial input).
Proof.
 unfold read_task_tail_work.
 apply (pbind_work_contract _ _ _ _ 36 1 60).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_z_work_contract. }
 intros address tokens0.
 apply (pbind_work_contract _ _ _ _ 36 1 58).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_z_work_contract. }
 intros pc tokens1.
 apply (pbind_work_contract _ _ _ _ 36 1 56).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_tag_work_contract. }
 intros phase tokens2.
 apply (pbind_work_contract _ _ _ _ 36 8 47).
 { eapply parser_work_contract_weaken with (rate:=8) (overhead:=8); try lia; apply read_operand_list_work_contract. }
 intros operands tokens3.
 apply (pbind_work_contract _ _ _ _ 36 36 10).
 { apply read_result_list_work_contract. }
 intros results tokens4.
 apply (pbind_work_contract _ _ _ _ 36 8 1).
 { eapply parser_work_contract_weaken with (rate:=8) (overhead:=8); try lia; apply read_cache_list_work_contract. }
 intros cache tokens5.
 eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Theorem read_task_work_contract input : parser_work_contract 36 64 input (read_task_work input).
Proof.
 unfold read_task_work; apply (pbind_work_contract _ _ _ _ 36 1 62).
 - eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_nat_work_contract.
 - apply read_task_tail_work_contract.
Qed.
Theorem read_task_work_consumes : parser_consumes read_task_work.
Proof.
 intros input value rest H; destruct input as [|serial tail]; [discriminate|].
 unfold read_task_work,pbind_work,read_nat_work in H.
 destruct (Z.leb 0 serial); [|discriminate]. cbn [fst snd] in H.
 pose proof (read_task_tail_work_contract (Z.to_nat serial) tail) as B.
 destruct (read_task_tail_work (Z.to_nat serial) tail) as [[[v last]|] work]; [|discriminate].
 inversion H; subst; unfold parser_work_contract in B; cbn [fst snd List.length] in *; lia.
Qed.
Print Assumptions read_task_work_reference.
Print Assumptions read_task_work_contract.
Print Assumptions read_task_work_consumes.
