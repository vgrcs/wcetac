(* SPDX-License-Identifier: BSD-3-Clause
   Byte-to-finite composition for the actual retained consumer metrics.
   Covers malformed input, limit exits, false bindings and semantic failures. *)
From Stdlib Require Import List String Arith Lia.
From WcetProof Require Import ConsumerWork ValidationWork ConsumerTransportBounds
 ValidationListBounds MemoryValidationListBounds CfgDiagnosticBytes MemoryPipelineDiagnosticBytes
 CfgValidationWork MemoryValidationWork WireInputWork WireConsumerPacketWork
 WireConsumerBindingWork BudgetScanWork CertificateBudgetWork NumericInputWire
 CfgBoundWire MemoryPipelineBoundWire CfgBudget MemoryPipelineBudget.
Local Open Scope nat_scope.
Ltac simplify_consumer_units :=
 unfold consumer_units,consumer_zero; cbn [consumer_documents consumer_decoding consumer_budget
 consumer_binding consumer_validation validation_units validation_zero validation_shape
 validation_preparation validation_entry_checks validation_pipeline validation_values
 validation_count_rows validation_timing_rows validation_capacity_edges validation_lp snd]; try change (validation_units validation_zero) with 0.
Definition cfg_decoded_validation_budget p m c :=
 match fst(cfg_decode_inputs_work input_conversion_invocation p m),
       fst(cfg_decode_packet_work input_conversion_invocation c) with
 |NumericInputDecoded input,NumericInputDecoded packet=>
 3*cfg_structural_size(cfg_packet_certificate packet)+39+
 cfg_certificate_validation_budget input (cfg_packet_certificate packet)
 |_,_=>0 end.
Theorem cfg_bytes_consumer_units_bound limits p m c :
 consumer_units(snd(cfg_diagnostic_bytes_work limits p m c))<=
 consumer_transport_budget p m c+cfg_decoded_validation_budget p m c.
Proof.
 pose proof(budget_documents_bound limits p m c) as Hd.
 pose proof(cfg_inputs_transport_bound input_conversion_invocation p m) as Hi.
 pose proof(cfg_packet_transport_bound input_conversion_invocation c) as Hp.
 pose proof(consumer_transport_sum p m c) as Hsum.
 unfold cfg_diagnostic_bytes_work;cbn zeta;rewrite consumer_charge_units.
 destruct(fst(budget_documents_work limits p m c));
 [rewrite consumer_charge_units|simplify_consumer_units;lia].
 unfold cfg_decoded_validation_budget.
 destruct(fst(cfg_decode_inputs_work input_conversion_invocation p m)) as [input| |];
 destruct(fst(cfg_decode_packet_work input_conversion_invocation c)) as [packet| |];
 try (simplify_consumer_units;lia).
 pose proof(cfg_work_within_work_bound limits (cfg_packet_certificate packet)) as Hbudget.
 pose proof(bind_bytes_work_bound input_conversion_invocation p m (cfg_packet_program packet)(cfg_packet_model packet)) as Hbinding.
 change (snd(cfg_packet_bound_work p m packet)<=binding_transport_budget input_conversion_invocation p m) in Hbinding.
 pose proof(cfg_validation_explicit_evidence_bound input (cfg_packet_certificate packet)) as Hfinite.
 rewrite consumer_charge_units.
 destruct(fst(cfg_work_within_work limits (cfg_packet_certificate packet)));
 [rewrite consumer_charge_units|simplify_consumer_units;lia].
 destruct(fst(cfg_packet_bound_work p m packet));simplify_consumer_units;lia.
Qed.
Print Assumptions cfg_bytes_consumer_units_bound.
Definition memory_decoded_validation_budget p m c :=
 match fst(memory_decode_inputs_work input_conversion_invocation p m),
       fst(memory_decode_packet_work input_conversion_invocation c) with
 |NumericInputDecoded input,NumericInputDecoded packet=>
 3*memory_structural_size(memory_packet_certificate packet)+43+
 memory_certificate_validation_budget input (memory_packet_certificate packet)
 |_,_=>0 end.
Theorem memory_bytes_consumer_units_bound limits p m c :
 consumer_units(snd(memory_diagnostic_bytes_work limits p m c))<=
 consumer_transport_budget p m c+memory_decoded_validation_budget p m c.
Proof.
 pose proof(budget_documents_bound limits p m c) as Hd.
 pose proof(memory_inputs_transport_bound input_conversion_invocation p m) as Hi.
 pose proof(memory_packet_transport_bound input_conversion_invocation c) as Hp.
 pose proof(consumer_transport_sum p m c) as Hsum.
 unfold memory_diagnostic_bytes_work;cbn zeta;rewrite consumer_charge_units.
 destruct(fst(budget_documents_work limits p m c));
 [rewrite consumer_charge_units|simplify_consumer_units;lia].
 unfold memory_decoded_validation_budget.
 destruct(fst(memory_decode_inputs_work input_conversion_invocation p m)) as [input| |];
 destruct(fst(memory_decode_packet_work input_conversion_invocation c)) as [packet| |];
 try (simplify_consumer_units;lia).
 pose proof(memory_work_within_work_bound limits (memory_packet_certificate packet)) as Hbudget.
 pose proof(bind_bytes_work_bound input_conversion_invocation p m (memory_packet_program packet)(memory_packet_model packet)) as Hbinding.
 change (snd(memory_packet_bound_work p m packet)<=binding_transport_budget input_conversion_invocation p m) in Hbinding.
 pose proof(memory_validation_explicit_evidence_bound input (memory_packet_certificate packet)) as Hfinite.
 rewrite consumer_charge_units.
 destruct(fst(memory_work_within_work limits (memory_packet_certificate packet)));
 [rewrite consumer_charge_units|simplify_consumer_units;lia].
 destruct(fst(memory_packet_bound_work p m packet));simplify_consumer_units;lia.
Qed.
Print Assumptions memory_bytes_consumer_units_bound.

From WcetProof Require Import LRDiagnostic LRValidationBounds.
Definition cfg_lr_decoded_validation_budget p m c :=
 match fst(cfg_lr_decode_inputs_work input_conversion_invocation p m),
       fst(cfg_lr_decode_packet_work input_conversion_invocation c) with
 |NumericInputDecoded(input,(theta,rho)),NumericInputDecoded packet=>
 3*cfg_structural_size(cfg_packet_certificate packet)+39+
 cfg_lr_diagnostic_budget input theta rho (cfg_packet_certificate packet)
 |_,_=>0 end.
Theorem cfg_lr_bytes_consumer_units_bound limits p m c :
 consumer_units(snd(cfg_lr_diagnostic_bytes_work limits p m c))<=
 consumer_transport_budget p m c+cfg_lr_decoded_validation_budget p m c.
Proof.
 pose proof(budget_documents_bound limits p m c) as Hd.
 pose proof(cfg_lr_inputs_transport_bound input_conversion_invocation p m) as Hi.
 pose proof(cfg_lr_packet_transport_bound input_conversion_invocation c) as Hp.
 pose proof(consumer_transport_sum p m c) as Hsum.
 unfold cfg_lr_diagnostic_bytes_work;cbn zeta;rewrite consumer_charge_units.
 destruct(fst(budget_documents_work limits p m c));
 [rewrite consumer_charge_units|simplify_consumer_units;lia].
 unfold cfg_lr_decoded_validation_budget.
 destruct(fst(cfg_lr_decode_inputs_work input_conversion_invocation p m)) as [[input [theta rho]]| |];
 destruct(fst(cfg_lr_decode_packet_work input_conversion_invocation c)) as [packet| |];
 try (simplify_consumer_units;lia).
 pose proof(cfg_work_within_work_bound limits (cfg_packet_certificate packet)) as Hbudget.
 pose proof(bind_bytes_work_bound input_conversion_invocation p m (cfg_packet_program packet)(cfg_packet_model packet)) as Hbinding.
 change (snd(cfg_packet_bound_work p m packet)<=binding_transport_budget input_conversion_invocation p m) in Hbinding.
 pose proof(cfg_lr_diagnostic_units_bound input theta rho (cfg_packet_certificate packet)) as Hfinite.
 rewrite consumer_charge_units.
 destruct(fst(cfg_work_within_work limits (cfg_packet_certificate packet)));
 [rewrite consumer_charge_units|simplify_consumer_units;lia].
 destruct(fst(cfg_packet_bound_work p m packet));simplify_consumer_units;lia.
Qed.
Print Assumptions cfg_lr_bytes_consumer_units_bound.
Definition memory_lr_decoded_validation_budget p m c :=
 match fst(memory_lr_decode_inputs_work input_conversion_invocation p m),
       fst(memory_lr_decode_packet_work input_conversion_invocation c) with
 |NumericInputDecoded(input,(theta,rho)),NumericInputDecoded packet=>
 3*memory_structural_size(memory_packet_certificate packet)+43+
 memory_lr_diagnostic_budget input theta rho (memory_packet_certificate packet)
 |_,_=>0 end.
Theorem memory_lr_bytes_consumer_units_bound limits p m c :
 consumer_units(snd(memory_lr_diagnostic_bytes_work limits p m c))<=
 consumer_transport_budget p m c+memory_lr_decoded_validation_budget p m c.
Proof.
 pose proof(budget_documents_bound limits p m c) as Hd.
 pose proof(memory_lr_inputs_transport_bound input_conversion_invocation p m) as Hi.
 pose proof(memory_lr_packet_transport_bound input_conversion_invocation c) as Hp.
 pose proof(consumer_transport_sum p m c) as Hsum.
 unfold memory_lr_diagnostic_bytes_work;cbn zeta;rewrite consumer_charge_units.
 destruct(fst(budget_documents_work limits p m c));
 [rewrite consumer_charge_units|simplify_consumer_units;lia].
 unfold memory_lr_decoded_validation_budget.
 destruct(fst(memory_lr_decode_inputs_work input_conversion_invocation p m)) as [[input [theta rho]]| |];
 destruct(fst(memory_lr_decode_packet_work input_conversion_invocation c)) as [packet| |];
 try (simplify_consumer_units;lia).
 pose proof(memory_work_within_work_bound limits (memory_packet_certificate packet)) as Hbudget.
 pose proof(bind_bytes_work_bound input_conversion_invocation p m (memory_packet_program packet)(memory_packet_model packet)) as Hbinding.
 change (snd(memory_packet_bound_work p m packet)<=binding_transport_budget input_conversion_invocation p m) in Hbinding.
 pose proof(memory_lr_diagnostic_units_bound input theta rho (memory_packet_certificate packet)) as Hfinite.
 rewrite consumer_charge_units.
 destruct(fst(memory_work_within_work limits (memory_packet_certificate packet)));
 [rewrite consumer_charge_units|simplify_consumer_units;lia].
 destruct(fst(memory_packet_bound_work p m packet));simplify_consumer_units;lia.
Qed.
Print Assumptions memory_lr_bytes_consumer_units_bound.
