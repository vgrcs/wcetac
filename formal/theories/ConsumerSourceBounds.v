(* SPDX-License-Identifier: BSD-3-Clause
   Source-entry composition of retained counters. Parsing, layout and encoding
   remain the separately declared F(source), not a measured constant. *)
From Stdlib Require Import List String Arith Lia.
From WcetProof Require Import ConsumerByteBounds ConsumerTransportBounds ConsumerWork ValidationWork
 ValidationListBounds MemoryValidationListBounds LRValidationBounds CfgAssemblyCheck MemoryAssemblyCheck
 CfgValidationWork MemoryValidationWork LRDiagnostic SourceInputWork SourceBindingWork
 Wire WireIntegerWork WireInputWork WireConsumerPacketWork BudgetScanWork CertificateBudgetWork
 NumericInputWire CfgBoundWire MemoryPipelineBoundWire CfgBudget MemoryPipelineBudget
 CfgInputWire MemoryPipelineInputWire CfgFiniteCertificate MemoryPipelineFinite.
Local Open Scope nat_scope.
Definition source_model_budget m :=15*String.length m+48+
 wire_conversion_work input_conversion_invocation(wire_words m nil).
Definition source_transport_budget s m c :=
 String.length s+23*String.length m+305*String.length c+522+
 2*wire_conversion_work input_conversion_invocation(wire_words m nil)+
 wire_conversion_work input_conversion_invocation(wire_words c nil).
Lemma source_transport_sum s m c :
 String.length s+String.length m+String.length c+5+source_model_budget m+
 packet_transport_budget input_conversion_invocation c+
 (7*String.length m+6+wire_conversion_work input_conversion_invocation(wire_words m nil))=
 source_transport_budget s m c.
Proof. unfold source_model_budget,packet_transport_budget,source_transport_budget;lia. Qed.
Lemma cfg_source_model_bound p m :
 snd(cfg_source_inputs_work input_conversion_invocation p m)<=source_model_budget m.
Proof. pose proof(cfg_source_inputs_work_bound input_conversion_invocation p m);unfold source_model_budget;lia. Qed.
Definition cfg_source_decoded_validation_budget p m c :=
 match fst(cfg_source_inputs_work input_conversion_invocation p m),
       fst(cfg_decode_packet_work input_conversion_invocation c) with
 |NumericInputDecoded input,NumericInputDecoded packet=>
 3*cfg_structural_size(cfg_packet_certificate packet)+39+
 cfg_certificate_validation_budget input (cfg_packet_certificate packet)
 +2*List.length(cfg_program_tokens(cfg_input_exit input)(cfg_input_code input))
 |_,_=>0 end.
Theorem cfg_source_bytes_consumer_units_bound limits p m c :
 consumer_units(snd(cfg_source_diagnostic_bytes_work limits p m c))<=
 source_transport_budget p m c+cfg_source_decoded_validation_budget p m c.
Proof.
 pose proof(budget_documents_bound limits p m c) as Hd.
 pose proof(cfg_source_model_bound p m) as Hi.
 pose proof(cfg_packet_transport_bound input_conversion_invocation c) as Hp.
 pose proof(source_transport_sum p m c) as Hsum.
 unfold cfg_source_diagnostic_bytes_work;cbn zeta;rewrite consumer_charge_units.
 destruct(fst(budget_documents_work limits p m c));
 [rewrite consumer_charge_units|simplify_consumer_units;lia].
 unfold cfg_source_decoded_validation_budget.
 destruct(fst(cfg_source_inputs_work input_conversion_invocation p m)) as [input| |];
 destruct(fst(cfg_decode_packet_work input_conversion_invocation c)) as [packet| |];
 try (simplify_consumer_units;lia).
 pose proof(cfg_work_within_work_bound limits (cfg_packet_certificate packet)) as Hbudget.
 pose proof(source_binding_work_bound input_conversion_invocation (cfg_program_tokens(cfg_input_exit input)(cfg_input_code input)) m (cfg_packet_program packet)(cfg_packet_model packet)) as Hbinding.
 change (snd(cfg_source_binding_work input m packet)<=7*String.length m+2*List.length(cfg_program_tokens(cfg_input_exit input)(cfg_input_code input))+6+wire_conversion_work input_conversion_invocation(wire_words m nil)) in Hbinding.
 pose proof(cfg_validation_explicit_evidence_bound input (cfg_packet_certificate packet)) as Hfinite.
 rewrite consumer_charge_units.
 destruct(fst(cfg_work_within_work limits (cfg_packet_certificate packet)));
 [rewrite consumer_charge_units|simplify_consumer_units;lia].
 destruct(fst(cfg_source_binding_work input m packet));simplify_consumer_units;lia.
Qed.
Print Assumptions cfg_source_bytes_consumer_units_bound.
Lemma cfg_source_lr_model_bound p m :
 snd(cfg_source_lr_inputs_work input_conversion_invocation p m)<=source_model_budget m.
Proof. pose proof(cfg_source_lr_inputs_work_bound input_conversion_invocation p m);unfold source_model_budget;lia. Qed.
Definition cfg_source_lr_decoded_validation_budget p m c :=
 match fst(cfg_source_lr_inputs_work input_conversion_invocation p m),
       fst(cfg_lr_decode_packet_work input_conversion_invocation c) with
 |NumericInputDecoded(input,(theta,rho)),NumericInputDecoded packet=>
 3*cfg_structural_size(cfg_packet_certificate packet)+39+
 cfg_lr_diagnostic_budget input theta rho (cfg_packet_certificate packet)
 +2*List.length(cfg_program_tokens(cfg_input_exit input)(cfg_input_code input))
 |_,_=>0 end.
Theorem cfg_source_lr_bytes_consumer_units_bound limits p m c :
 consumer_units(snd(cfg_source_lr_diagnostic_bytes_work limits p m c))<=
 source_transport_budget p m c+cfg_source_lr_decoded_validation_budget p m c.
Proof.
 pose proof(budget_documents_bound limits p m c) as Hd.
 pose proof(cfg_source_lr_model_bound p m) as Hi.
 pose proof(cfg_lr_packet_transport_bound input_conversion_invocation c) as Hp.
 pose proof(source_transport_sum p m c) as Hsum.
 unfold cfg_source_lr_diagnostic_bytes_work;cbn zeta;rewrite consumer_charge_units.
 destruct(fst(budget_documents_work limits p m c));
 [rewrite consumer_charge_units|simplify_consumer_units;lia].
 unfold cfg_source_lr_decoded_validation_budget.
 destruct(fst(cfg_source_lr_inputs_work input_conversion_invocation p m)) as [[input [theta rho]]| |];
 destruct(fst(cfg_lr_decode_packet_work input_conversion_invocation c)) as [packet| |];
 try (simplify_consumer_units;lia).
 pose proof(cfg_work_within_work_bound limits (cfg_packet_certificate packet)) as Hbudget.
 pose proof(source_binding_work_bound input_conversion_invocation (cfg_program_tokens(cfg_input_exit input)(cfg_input_code input)) m (cfg_packet_program packet)(cfg_packet_model packet)) as Hbinding.
 change (snd(cfg_source_binding_work input m packet)<=7*String.length m+2*List.length(cfg_program_tokens(cfg_input_exit input)(cfg_input_code input))+6+wire_conversion_work input_conversion_invocation(wire_words m nil)) in Hbinding.
 pose proof(cfg_lr_diagnostic_units_bound input theta rho (cfg_packet_certificate packet)) as Hfinite.
 rewrite consumer_charge_units.
 destruct(fst(cfg_work_within_work limits (cfg_packet_certificate packet)));
 [rewrite consumer_charge_units|simplify_consumer_units;lia].
 destruct(fst(cfg_source_binding_work input m packet));simplify_consumer_units;lia.
Qed.
Print Assumptions cfg_source_lr_bytes_consumer_units_bound.
Lemma memory_source_model_bound p m :
 snd(memory_source_inputs_work input_conversion_invocation p m)<=source_model_budget m.
Proof. pose proof(memory_source_inputs_work_bound input_conversion_invocation p m);unfold source_model_budget;lia. Qed.
Definition memory_source_decoded_validation_budget p m c :=
 match fst(memory_source_inputs_work input_conversion_invocation p m),
       fst(memory_decode_packet_work input_conversion_invocation c) with
 |NumericInputDecoded input,NumericInputDecoded packet=>
 3*memory_structural_size(memory_packet_certificate packet)+43+
 memory_certificate_validation_budget input (memory_packet_certificate packet)
 +2*List.length(memory_program_tokens(memory_input_exit input)(memory_input_code input))
 |_,_=>0 end.
Theorem memory_source_bytes_consumer_units_bound limits p m c :
 consumer_units(snd(memory_source_diagnostic_bytes_work limits p m c))<=
 source_transport_budget p m c+memory_source_decoded_validation_budget p m c.
Proof.
 pose proof(budget_documents_bound limits p m c) as Hd.
 pose proof(memory_source_model_bound p m) as Hi.
 pose proof(memory_packet_transport_bound input_conversion_invocation c) as Hp.
 pose proof(source_transport_sum p m c) as Hsum.
 unfold memory_source_diagnostic_bytes_work;cbn zeta;rewrite consumer_charge_units.
 destruct(fst(budget_documents_work limits p m c));
 [rewrite consumer_charge_units|simplify_consumer_units;lia].
 unfold memory_source_decoded_validation_budget.
 destruct(fst(memory_source_inputs_work input_conversion_invocation p m)) as [input| |];
 destruct(fst(memory_decode_packet_work input_conversion_invocation c)) as [packet| |];
 try (simplify_consumer_units;lia).
 pose proof(memory_work_within_work_bound limits (memory_packet_certificate packet)) as Hbudget.
 pose proof(source_binding_work_bound input_conversion_invocation (memory_program_tokens(memory_input_exit input)(memory_input_code input)) m (memory_packet_program packet)(memory_packet_model packet)) as Hbinding.
 change (snd(memory_source_binding_work input m packet)<=7*String.length m+2*List.length(memory_program_tokens(memory_input_exit input)(memory_input_code input))+6+wire_conversion_work input_conversion_invocation(wire_words m nil)) in Hbinding.
 pose proof(memory_validation_explicit_evidence_bound input (memory_packet_certificate packet)) as Hfinite.
 rewrite consumer_charge_units.
 destruct(fst(memory_work_within_work limits (memory_packet_certificate packet)));
 [rewrite consumer_charge_units|simplify_consumer_units;lia].
 destruct(fst(memory_source_binding_work input m packet));simplify_consumer_units;lia.
Qed.
Print Assumptions memory_source_bytes_consumer_units_bound.
Lemma memory_source_lr_model_bound p m :
 snd(memory_source_lr_inputs_work input_conversion_invocation p m)<=source_model_budget m.
Proof. pose proof(memory_source_lr_inputs_work_bound input_conversion_invocation p m);unfold source_model_budget;lia. Qed.
Definition memory_source_lr_decoded_validation_budget p m c :=
 match fst(memory_source_lr_inputs_work input_conversion_invocation p m),
       fst(memory_lr_decode_packet_work input_conversion_invocation c) with
 |NumericInputDecoded(input,(theta,rho)),NumericInputDecoded packet=>
 3*memory_structural_size(memory_packet_certificate packet)+43+
 memory_lr_diagnostic_budget input theta rho (memory_packet_certificate packet)
 +2*List.length(memory_program_tokens(memory_input_exit input)(memory_input_code input))
 |_,_=>0 end.
Theorem memory_source_lr_bytes_consumer_units_bound limits p m c :
 consumer_units(snd(memory_source_lr_diagnostic_bytes_work limits p m c))<=
 source_transport_budget p m c+memory_source_lr_decoded_validation_budget p m c.
Proof.
 pose proof(budget_documents_bound limits p m c) as Hd.
 pose proof(memory_source_lr_model_bound p m) as Hi.
 pose proof(memory_lr_packet_transport_bound input_conversion_invocation c) as Hp.
 pose proof(source_transport_sum p m c) as Hsum.
 unfold memory_source_lr_diagnostic_bytes_work;cbn zeta;rewrite consumer_charge_units.
 destruct(fst(budget_documents_work limits p m c));
 [rewrite consumer_charge_units|simplify_consumer_units;lia].
 unfold memory_source_lr_decoded_validation_budget.
 destruct(fst(memory_source_lr_inputs_work input_conversion_invocation p m)) as [[input [theta rho]]| |];
 destruct(fst(memory_lr_decode_packet_work input_conversion_invocation c)) as [packet| |];
 try (simplify_consumer_units;lia).
 pose proof(memory_work_within_work_bound limits (memory_packet_certificate packet)) as Hbudget.
 pose proof(source_binding_work_bound input_conversion_invocation (memory_program_tokens(memory_input_exit input)(memory_input_code input)) m (memory_packet_program packet)(memory_packet_model packet)) as Hbinding.
 change (snd(memory_source_binding_work input m packet)<=7*String.length m+2*List.length(memory_program_tokens(memory_input_exit input)(memory_input_code input))+6+wire_conversion_work input_conversion_invocation(wire_words m nil)) in Hbinding.
 pose proof(memory_lr_diagnostic_units_bound input theta rho (memory_packet_certificate packet)) as Hfinite.
 rewrite consumer_charge_units.
 destruct(fst(memory_work_within_work limits (memory_packet_certificate packet)));
 [rewrite consumer_charge_units|simplify_consumer_units;lia].
 destruct(fst(memory_source_binding_work input m packet));simplify_consumer_units;lia.
Qed.
Print Assumptions memory_source_lr_bytes_consumer_units_bound.
