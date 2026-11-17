(* SPDX-License-Identifier: BSD-3-Clause
   Whole-entry bounds for retained structural/invocation metrics. A numerical
   conversion is counted as an invocation, not a constant-time bit operation.
   Domain operations and the source frontend retain separate costs. *)
From Stdlib Require Import List String Arith Lia.
From WcetProof Require Import ConsumerTransportBounds ConsumerByteBounds ConsumerSourceBounds
 ConsumerWork Wire WireIntegerWork WireInputWork WireDecodeWork
 CfgDiagnosticBytes MemoryPipelineDiagnosticBytes LRDiagnostic CfgAssemblyCheck MemoryAssemblyCheck.
Local Open Scope nat_scope.
Lemma conversion_invocations words :
 wire_conversion_work input_conversion_invocation words=List.length words.
Proof. induction words as [|word words IH];[reflexivity|].
 cbn [wire_conversion_work input_conversion_invocation snd List.length];rewrite IH;reflexivity. Qed.
Lemma conversion_invocations_bytes bytes :
 wire_conversion_work input_conversion_invocation(wire_words bytes nil)<=String.length bytes.
Proof. rewrite conversion_invocations;pose proof(wire_word_count_bound bytes nil);cbn in H;lia. Qed.
Theorem typed_transport_linear p m c :
 consumer_transport_budget p m c<=29*String.length p+25*String.length m+306*String.length c+545.
Proof.
 unfold consumer_transport_budget.
 pose proof(conversion_invocations_bytes p);pose proof(conversion_invocations_bytes m);pose proof(conversion_invocations_bytes c);lia.
Qed.
Theorem source_transport_linear s m c :
 source_transport_budget s m c<=String.length s+25*String.length m+306*String.length c+522.
Proof.
 unfold source_transport_budget.
 pose proof(conversion_invocations_bytes m);pose proof(conversion_invocations_bytes c);lia.
Qed.
Theorem cfg_whole_retained_bound limits p m c :
 consumer_units(snd(cfg_diagnostic_bytes_work limits p m c))<=
 29*String.length p+25*String.length m+306*String.length c+545+cfg_decoded_validation_budget p m c.
Proof.
 pose proof(cfg_bytes_consumer_units_bound limits p m c).
 pose proof(typed_transport_linear p m c);lia.
Qed.
Print Assumptions cfg_whole_retained_bound.
Theorem cfg_lr_whole_retained_bound limits p m c :
 consumer_units(snd(cfg_lr_diagnostic_bytes_work limits p m c))<=
 29*String.length p+25*String.length m+306*String.length c+545+cfg_lr_decoded_validation_budget p m c.
Proof.
 pose proof(cfg_lr_bytes_consumer_units_bound limits p m c).
 pose proof(typed_transport_linear p m c);lia.
Qed.
Print Assumptions cfg_lr_whole_retained_bound.
Theorem memory_whole_retained_bound limits p m c :
 consumer_units(snd(memory_diagnostic_bytes_work limits p m c))<=
 29*String.length p+25*String.length m+306*String.length c+545+memory_decoded_validation_budget p m c.
Proof.
 pose proof(memory_bytes_consumer_units_bound limits p m c).
 pose proof(typed_transport_linear p m c);lia.
Qed.
Print Assumptions memory_whole_retained_bound.
Theorem memory_lr_whole_retained_bound limits p m c :
 consumer_units(snd(memory_lr_diagnostic_bytes_work limits p m c))<=
 29*String.length p+25*String.length m+306*String.length c+545+memory_lr_decoded_validation_budget p m c.
Proof.
 pose proof(memory_lr_bytes_consumer_units_bound limits p m c).
 pose proof(typed_transport_linear p m c);lia.
Qed.
Print Assumptions memory_lr_whole_retained_bound.
Theorem cfg_source_whole_retained_bound limits p m c :
 consumer_units(snd(cfg_source_diagnostic_bytes_work limits p m c))<=
 String.length p+25*String.length m+306*String.length c+522+cfg_source_decoded_validation_budget p m c.
Proof.
 pose proof(cfg_source_bytes_consumer_units_bound limits p m c).
 pose proof(source_transport_linear p m c);lia.
Qed.
Print Assumptions cfg_source_whole_retained_bound.
Theorem cfg_source_lr_whole_retained_bound limits p m c :
 consumer_units(snd(cfg_source_lr_diagnostic_bytes_work limits p m c))<=
 String.length p+25*String.length m+306*String.length c+522+cfg_source_lr_decoded_validation_budget p m c.
Proof.
 pose proof(cfg_source_lr_bytes_consumer_units_bound limits p m c).
 pose proof(source_transport_linear p m c);lia.
Qed.
Print Assumptions cfg_source_lr_whole_retained_bound.
Theorem memory_source_whole_retained_bound limits p m c :
 consumer_units(snd(memory_source_diagnostic_bytes_work limits p m c))<=
 String.length p+25*String.length m+306*String.length c+522+memory_source_decoded_validation_budget p m c.
Proof.
 pose proof(memory_source_bytes_consumer_units_bound limits p m c).
 pose proof(source_transport_linear p m c);lia.
Qed.
Print Assumptions memory_source_whole_retained_bound.
Theorem memory_source_lr_whole_retained_bound limits p m c :
 consumer_units(snd(memory_source_lr_diagnostic_bytes_work limits p m c))<=
 String.length p+25*String.length m+306*String.length c+522+memory_source_lr_decoded_validation_budget p m c.
Proof.
 pose proof(memory_source_lr_bytes_consumer_units_bound limits p m c).
 pose proof(source_transport_linear p m c);lia.
Qed.
Print Assumptions memory_source_lr_whole_retained_bound.
