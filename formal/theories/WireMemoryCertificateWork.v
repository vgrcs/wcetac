(* SPDX-License-Identifier: BSD-3-Clause
   Memory certificate transport; no semantic memory/invariant checks. *)
From Stdlib Require Import List ZArith Arith Lia.
From WcetProof Require Import Wire WireParserWork WireParserComposition
 WireCfgValueWork WireCfgCountWork WireCfgTagsWork WirePipelineCoreWork
 WireScalarWork WireFlowWork WireCfgCertificateWork CfgFiniteCertificate
 MemoryPipelineCertificateWire MemoryPipelineFinite WordMemory CollectingCertificateWire.
Local Open Scope nat_scope.
Definition memory_read_cell_work : work_parser word_cell := fun input =>
 match input with
 | nil => (None,1)
 | tag::rest => match tag with
   | Z0 => (Some(UninitializedWord,rest),2)
   | Zpos xH => let parsed := read_interval_work rest in
     (option_map (fun result => (InitializedWord (fst result),snd result)) (fst parsed),2+snd parsed)
   | _ => (None,2) end
 end.
Theorem memory_read_cell_work_reference input :
 fst (memory_read_cell_work input) = memory_read_cell input.
Proof.
 destruct input as [|tag rest]; [reflexivity|].
 destruct tag as [|[p|p|]|p]; try reflexivity.
 unfold memory_read_cell_work,memory_read_cell,pbind,read_z,preturn.
 cbn [fst]; rewrite read_interval_work_reference.
 destruct (collecting_read_interval rest) as [[bounds last]|]; reflexivity.
Qed.
Theorem memory_read_cell_work_contract input :
 parser_work_contract 1 7 input (memory_read_cell_work input).
Proof.
 destruct input as [|tag rest]; [unfold parser_work_contract; cbn; lia|].
 destruct tag as [|[p|p|]|p]; try (unfold parser_work_contract; cbn; intuition lia).
 pose proof (read_interval_work_contract rest) as H.
 unfold memory_read_cell_work.
 destruct (read_interval_work rest) as [[[bounds last]|] work];
 unfold parser_work_contract in H |- *; cbn [fst snd option_map List.length] in *; intuition lia.
Qed.
Theorem memory_read_cell_work_consumes : parser_consumes memory_read_cell_work.
Proof.
 intros input value rest H; rewrite memory_read_cell_work_reference in H.
 destruct input as [|tag tail]; [discriminate|].
 destruct tag as [|[p|p|]|p]; try discriminate;
 unfold memory_read_cell,collecting_read_interval,pbind,read_z,preturn in H.
 - inversion H; subst; cbn; lia.
 - destruct tail as [|lower [|upper last]]; try discriminate.
   inversion H; subst; cbn; lia.
Qed.
Lemma memory_cells_work_contract input :
 parser_work_contract 10 10 input (read_list_work memory_read_cell_work input).
Proof.
 change (parser_work_contract (1+7+2) (7+3) input (read_list_work memory_read_cell_work input)).
 apply read_list_consumed_contract; [apply memory_read_cell_work_contract|apply memory_read_cell_work_consumes].
Qed.
Definition memory_read_value_tail_work (value:cfg_finite_value) := pbind_work (read_list_work memory_read_cell_work) (fun rest => preturn_work (value,rest)).
Definition memory_read_value_work := pbind_work cfg_read_value_work memory_read_value_tail_work.
Theorem memory_read_value_work_reference input : fst (memory_read_value_work input) = memory_read_value input.
Proof.
 unfold memory_read_value_work,memory_read_value_tail_work,memory_read_value,collecting_read_list.
 apply pbind_work_reference; [apply cfg_read_value_work_reference|].
 intros; apply pbind_work_reference; [intros; apply read_list_work_reference; apply memory_read_cell_work_reference|].
 intros; apply preturn_work_reference.
Qed.
Lemma memory_read_value_tail_work_contract value input : parser_work_contract 10 12 input (memory_read_value_tail_work value input).
Proof.
 unfold memory_read_value_tail_work; apply (pbind_work_contract _ _ _ _ 10 10 1).
 - apply memory_cells_work_contract.
 - intros; eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Theorem memory_read_value_work_contract input : parser_work_contract 10 31 input (memory_read_value_work input).
Proof.
 unfold memory_read_value_work; apply (pbind_work_contract _ _ _ _ 10 18 12).
 - eapply parser_work_contract_weaken with (rate:=8) (overhead:=18); try lia; apply cfg_read_value_work_contract.
 - apply memory_read_value_tail_work_contract.
Qed.
Theorem memory_read_value_work_consumes : parser_consumes memory_read_value_work.
Proof.
 intros input value rest H; unfold memory_read_value_work,pbind_work in H.
 destruct (cfg_read_value_work input) as [[[v suffix]|] work] eqn:E; [|discriminate].
 pose proof (cfg_read_value_work_consumes input v suffix ltac:(now rewrite E)) as Hfirst.
 cbn [fst snd] in H.
 pose proof (memory_read_value_tail_work_contract v suffix) as B.
 destruct (memory_read_value_tail_work v suffix) as [[[a last]|] work']; [|discriminate].
 inversion H; subst; unfold parser_work_contract in B; cbn [fst snd] in *; lia.
Qed.
Lemma memory_read_value_list_work_contract input : parser_work_contract 43 34 input (read_list_work memory_read_value_work input).
Proof.
 change (parser_work_contract (10+31+2) (31+3) input (read_list_work memory_read_value_work input)).
 apply read_list_consumed_contract; [apply memory_read_value_work_contract|apply memory_read_value_work_consumes].
Qed.
Definition memory_read_annotation_tail_work (value:memory_finite_value) := pbind_work read_core_work (fun rest => preturn_work (value,rest)).
Definition memory_read_annotation_work := pbind_work memory_read_value_work memory_read_annotation_tail_work.
Theorem memory_read_annotation_work_reference input : fst (memory_read_annotation_work input) = memory_read_annotation input.
Proof.
 unfold memory_read_annotation_work,memory_read_annotation_tail_work,memory_read_annotation,collecting_read_list.
 apply pbind_work_reference; [apply memory_read_value_work_reference|].
 intros; apply pbind_work_reference; [intros; apply read_core_work_reference|].
 intros; apply preturn_work_reference.
Qed.
Lemma memory_read_annotation_tail_work_contract value input : parser_work_contract 36 228 input (memory_read_annotation_tail_work value input).
Proof.
 unfold memory_read_annotation_tail_work; apply (pbind_work_contract _ _ _ _ 36 226 1).
 - apply read_core_work_contract.
 - intros; eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Theorem memory_read_annotation_work_contract input : parser_work_contract 36 260 input (memory_read_annotation_work input).
Proof.
 unfold memory_read_annotation_work; apply (pbind_work_contract _ _ _ _ 36 31 228).
 - eapply parser_work_contract_weaken with (rate:=10) (overhead:=31); try lia; apply memory_read_value_work_contract.
 - apply memory_read_annotation_tail_work_contract.
Qed.
Theorem memory_read_annotation_work_consumes : parser_consumes memory_read_annotation_work.
Proof.
 intros input value rest H; unfold memory_read_annotation_work,pbind_work in H.
 destruct (memory_read_value_work input) as [[[v suffix]|] work] eqn:E; [|discriminate].
 pose proof (memory_read_value_work_consumes input v suffix ltac:(now rewrite E)) as Hfirst.
 cbn [fst snd] in H.
 pose proof (memory_read_annotation_tail_work_contract v suffix) as B.
 destruct (memory_read_annotation_tail_work v suffix) as [[[a last]|] work']; [|discriminate].
 inversion H; subst; unfold parser_work_contract in B; cbn [fst snd] in *; lia.
Qed.
Lemma memory_read_annotation_list_work_contract input : parser_work_contract 298 263 input (read_list_work memory_read_annotation_work input).
Proof.
 change (parser_work_contract (36+260+2) (260+3) input (read_list_work memory_read_annotation_work input)).
 apply read_list_consumed_contract; [apply memory_read_annotation_work_contract|apply memory_read_annotation_work_consumes].
Qed.
Definition memory_read_certificate_work :=
 pbind_work read_nat_work (fun entry =>
 pbind_work (read_list_work memory_read_annotation_work) (fun annotations =>
 pbind_work cfg_read_coverage_work (fun coverage =>
 pbind_work (read_list_work (read_list_work read_nat_work)) (fun dimensions =>
 pbind_work (read_list_work read_nat_work) (fun projection =>
 pbind_work read_nat_work (fun value_entry =>
 pbind_work (read_list_work memory_read_value_work) (fun value_rows =>
 pbind_work cfg_read_coverage_work (fun value_coverage =>
 pbind_work (read_list_work read_z_work) (fun sites =>
 pbind_work (read_list_work cfg_read_term_work) (fun terms =>
 pbind_work (read_list_work cfg_read_zpair_work) (fun offsets =>
 pbind_work read_z_work (fun upper =>
 pbind_work (read_list_work cfg_read_zpair_work) (fun ranks =>
 pbind_work read_z_work (fun rank_cap =>
 pbind_work read_flow_graph_work (fun flow =>
 pbind_work read_flow_witness_work (fun lp =>
 preturn_work (MemoryFiniteCertificate entry annotations coverage dimensions projection value_entry value_rows value_coverage sites terms offsets upper ranks rank_cap flow lp))))))))))))))))).
Theorem memory_read_certificate_work_reference input :
 fst (memory_read_certificate_work input) = memory_read_certificate input.
Proof.
 unfold memory_read_certificate_work,memory_read_certificate,collecting_read_list.
 apply pbind_work_reference.
 { intros; apply read_nat_work_reference. }
 intros entry tokens0.
 apply pbind_work_reference.
 { intros; apply read_list_work_reference; apply memory_read_annotation_work_reference. }
 intros annotations tokens1.
 apply pbind_work_reference.
 { intros; apply cfg_read_coverage_work_reference. }
 intros coverage tokens2.
 apply pbind_work_reference.
 { intros; apply read_list_work_reference; intros; apply read_list_work_reference; apply read_nat_work_reference. }
 intros dimensions tokens3.
 apply pbind_work_reference.
 { intros; apply read_list_work_reference; apply read_nat_work_reference. }
 intros projection tokens4.
 apply pbind_work_reference.
 { intros; apply read_nat_work_reference. }
 intros value_entry tokens5.
 apply pbind_work_reference.
 { intros; apply read_list_work_reference; apply memory_read_value_work_reference. }
 intros value_rows tokens6.
 apply pbind_work_reference.
 { intros; apply cfg_read_coverage_work_reference. }
 intros value_coverage tokens7.
 apply pbind_work_reference.
 { intros; apply read_list_work_reference; apply read_z_work_reference. }
 intros sites tokens8.
 apply pbind_work_reference.
 { intros; apply read_list_work_reference; apply cfg_read_term_work_reference. }
 intros terms tokens9.
 apply pbind_work_reference.
 { intros; apply read_list_work_reference; apply cfg_read_zpair_work_reference. }
 intros offsets tokens10.
 apply pbind_work_reference.
 { intros; apply read_z_work_reference. }
 intros upper tokens11.
 apply pbind_work_reference.
 { intros; apply read_list_work_reference; apply cfg_read_zpair_work_reference. }
 intros ranks tokens12.
 apply pbind_work_reference.
 { intros; apply read_z_work_reference. }
 intros rank_cap tokens13.
 apply pbind_work_reference.
 { intros; apply read_flow_graph_work_reference. }
 intros flow tokens14.
 apply pbind_work_reference.
 { intros; apply read_flow_witness_work_reference. }
 intros lp tokens15.
 apply preturn_work_reference.
Qed.
Theorem memory_read_certificate_work_contract input :
 parser_work_contract 298 443 input (memory_read_certificate_work input).
Proof.
 unfold memory_read_certificate_work.
 apply (pbind_work_contract _ _ _ _ 298 1 441).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_nat_work_contract. }
 intros entry tokens0.
 apply (pbind_work_contract _ _ _ _ 298 263 177).
 { eapply parser_work_contract_weaken with (rate:=298) (overhead:=263); try lia; apply memory_read_annotation_list_work_contract. }
 intros annotations tokens1.
 apply (pbind_work_contract _ _ _ _ 298 7 169).
 { eapply parser_work_contract_weaken with (rate:=10) (overhead:=7); try lia; apply cfg_read_coverage_work_contract. }
 intros coverage tokens2.
 apply (pbind_work_contract _ _ _ _ 298 7 161).
 { eapply parser_work_contract_weaken with (rate:=10) (overhead:=7); try lia; apply cfg_dimensions_work_contract. }
 intros dimensions tokens3.
 apply (pbind_work_contract _ _ _ _ 298 4 156).
 { eapply parser_work_contract_weaken with (rate:=4) (overhead:=4); try lia; apply read_nat_list_contract. }
 intros projection tokens4.
 apply (pbind_work_contract _ _ _ _ 298 1 154).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_nat_work_contract. }
 intros value_entry tokens5.
 apply (pbind_work_contract _ _ _ _ 298 34 119).
 { eapply parser_work_contract_weaken with (rate:=43) (overhead:=34); try lia; apply memory_read_value_list_work_contract. }
 intros value_rows tokens6.
 apply (pbind_work_contract _ _ _ _ 298 7 111).
 { eapply parser_work_contract_weaken with (rate:=10) (overhead:=7); try lia; apply cfg_read_coverage_work_contract. }
 intros value_coverage tokens7.
 apply (pbind_work_contract _ _ _ _ 298 4 106).
 { eapply parser_work_contract_weaken with (rate:=4) (overhead:=4); try lia; apply cfg_sites_work_contract. }
 intros sites tokens8.
 apply (pbind_work_contract _ _ _ _ 298 32 73).
 { eapply parser_work_contract_weaken with (rate:=32) (overhead:=32); try lia; apply cfg_term_list_work_contract. }
 intros terms tokens9.
 apply (pbind_work_contract _ _ _ _ 298 8 64).
 { eapply parser_work_contract_weaken with (rate:=8) (overhead:=8); try lia; apply cfg_zpair_list_work_contract. }
 intros offsets tokens10.
 apply (pbind_work_contract _ _ _ _ 298 1 62).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_z_work_contract. }
 intros upper tokens11.
 apply (pbind_work_contract _ _ _ _ 298 8 53).
 { eapply parser_work_contract_weaken with (rate:=8) (overhead:=8); try lia; apply cfg_zpair_list_work_contract. }
 intros ranks tokens12.
 apply (pbind_work_contract _ _ _ _ 298 1 51).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_z_work_contract. }
 intros rank_cap tokens13.
 apply (pbind_work_contract _ _ _ _ 298 20 30).
 { eapply parser_work_contract_weaken with (rate:=12) (overhead:=20); try lia; apply read_flow_graph_work_contract. }
 intros flow tokens14.
 apply (pbind_work_contract _ _ _ _ 298 28 1).
 { eapply parser_work_contract_weaken with (rate:=4) (overhead:=28); try lia; apply read_flow_witness_work_contract. }
 intros lp tokens15.
 eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Theorem memory_read_certificate_work_linear input :
 snd (memory_read_certificate_work input) <= 298 * List.length input + 443.
Proof.
 pose proof (memory_read_certificate_work_contract input) as H.
 destruct (memory_read_certificate_work input) as [[[value rest]|] work];
 unfold parser_work_contract in H; cbn [fst snd] in *; intuition nia.
Qed.
Print Assumptions memory_read_certificate_work_reference.
Print Assumptions memory_read_certificate_work_contract.
Print Assumptions memory_read_certificate_work_linear.
