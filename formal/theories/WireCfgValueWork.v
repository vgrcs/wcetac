(* SPDX-License-Identifier: BSD-3-Clause
   Current CFG value-record transport accounting. No inclusion, convergence or
   invariant-closure checking is measured or changed here. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import Wire WireParserWork WireParserComposition WireCfgTagsWork
 CfgCertificateWire CollectingCertificateWire CfgFiniteCertificate Word32.
Local Open Scope nat_scope.
Definition read_interval_work := pbind_work read_z_work (fun lower =>
 pbind_work read_z_work (fun upper => preturn_work (SignedInterval lower upper))).
Lemma read_interval_work_reference input :
 fst (read_interval_work input) = collecting_read_interval input.
Proof.
 unfold read_interval_work,collecting_read_interval.
 apply pbind_work_reference; [apply read_z_work_reference|].
 intros; apply pbind_work_reference; [apply read_z_work_reference|].
 intros; apply preturn_work_reference.
Qed.
Lemma read_interval_work_contract input : parser_work_contract 1 5 input (read_interval_work input).
Proof.
 unfold read_interval_work.
 apply (pbind_work_contract _ _ _ _ 1 1 3); [apply read_z_work_contract|].
 intros; apply (pbind_work_contract _ _ _ _ 1 1 1); [apply read_z_work_contract|].
 intros; eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Lemma read_interval_work_consumes : parser_consumes read_interval_work.
Proof.
 intros input value rest H; rewrite read_interval_work_reference in H.
 unfold collecting_read_interval,pbind,read_z,preturn in H.
 destruct input as [|lower [|upper tail]]; try discriminate.
 inversion H; subst; cbn [List.length]; lia.
Qed.
Definition cfg_value_tail_work pc :=
 pbind_work (read_list_work read_interval_work) (fun regs =>
 pbind_work cfg_read_bool_work (fun zero =>
 pbind_work cfg_read_flag_work (fun signed =>
 pbind_work cfg_read_flag_work (fun unsigned =>
 preturn_work (CfgFiniteValue pc regs zero signed unsigned))))).
Definition cfg_read_value_work := pbind_work read_z_work cfg_value_tail_work.
Theorem cfg_read_value_work_reference input :
 fst (cfg_read_value_work input) = cfg_read_value input.
Proof.
 unfold cfg_read_value_work,cfg_value_tail_work,cfg_read_value,collecting_read_list.
 apply pbind_work_reference; [apply read_z_work_reference|].
 intros pc tokens; apply pbind_work_reference.
 - intros; apply read_list_work_reference; apply read_interval_work_reference.
 - intros regs tokens'; apply pbind_work_reference; [apply cfg_read_bool_work_reference|].
   intros zero tokens''; apply pbind_work_reference; [apply cfg_read_flag_work_reference|].
   intros signed tokens'''; apply pbind_work_reference; [apply cfg_read_flag_work_reference|].
   intros; apply preturn_work_reference.
Qed.
Lemma cfg_value_tail_work_contract pc input :
 parser_work_contract 8 16 input (cfg_value_tail_work pc input).
Proof.
 unfold cfg_value_tail_work.
 apply (pbind_work_contract _ _ _ _ 8 8 7).
 - change (parser_work_contract (1+5+2) (5+3) input (read_list_work read_interval_work input)).
   apply read_list_consumed_contract; [apply read_interval_work_contract|apply read_interval_work_consumes].
 - intros regs tokens; apply (pbind_work_contract _ _ _ _ 8 1 5).
   + eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_tag_work_contract.
   + intros zero tokens'; apply (pbind_work_contract _ _ _ _ 8 1 3).
     * eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_tag_work_contract.
     * intros signed tokens''; apply (pbind_work_contract _ _ _ _ 8 1 1).
       -- eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_tag_work_contract.
       -- intros; eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Theorem cfg_read_value_work_contract input :
 parser_work_contract 8 18 input (cfg_read_value_work input).
Proof.
 unfold cfg_read_value_work; apply (pbind_work_contract _ _ _ _ 8 1 16).
 - eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_z_work_contract.
 - apply cfg_value_tail_work_contract.
Qed.
Theorem cfg_read_value_work_consumes : parser_consumes cfg_read_value_work.
Proof.
 intros input value rest H; destruct input as [|pc tail]; [discriminate|].
 unfold cfg_read_value_work,pbind_work,read_z_work,read_z in H; cbn [fst snd] in H.
 pose proof (cfg_value_tail_work_contract pc tail) as B.
 destruct (cfg_value_tail_work pc tail) as [[[v last]|] work]; [|discriminate].
 inversion H; subst. unfold parser_work_contract in B; cbn [fst snd List.length] in *; lia.
Qed.
Theorem cfg_value_list_work_contract input :
 parser_work_contract 28 21 input (read_list_work cfg_read_value_work input).
Proof.
 change (parser_work_contract (8+18+2) (18+3) input (read_list_work cfg_read_value_work input)).
 apply read_list_consumed_contract; [apply cfg_read_value_work_contract|apply cfg_read_value_work_consumes].
Qed.
Print Assumptions cfg_read_value_work_reference.
Print Assumptions cfg_read_value_work_contract.
Print Assumptions cfg_read_value_work_consumes.
Print Assumptions cfg_value_list_work_contract.
