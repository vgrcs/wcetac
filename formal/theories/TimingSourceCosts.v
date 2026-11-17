(* SPDX-License-Identifier: BSD-3-Clause
   Assembly entry points retain the same timing prices after verified
   loading. Frontend cost F(source) remains separate. *)
From Stdlib Require Import List String Arith Lia.
From WcetProof Require Import TimingByteCosts TimingFiniteCosts
 TimingValidationCosts ConsumerWork ValidationWork CfgAssemblyCheck MemoryAssemblyCheck
 CfgDiagnosticBytes MemoryPipelineDiagnosticBytes LRDiagnostic CfgValidationWork MemoryValidationWork
 WireInputWork WireConsumerPacketWork BudgetScanWork CertificateBudgetWork NumericInputWire
 CfgBoundWire MemoryPipelineBoundWire CfgBudget MemoryPipelineBudget SourceInputWork SourceBindingWork.
Local Open Scope nat_scope.
Theorem cfg_source_bytes_timing_cost_bound prices limits p m c :
 consumer_timing_cost prices(snd(cfg_source_diagnostic_bytes_work limits p m c))<=
 cfg_packet_timing_budget prices c.
Proof.
 unfold cfg_source_diagnostic_bytes_work;cbn zeta.
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(budget_documents_work limits p m c));[|timing_transport_zero].
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 unfold cfg_packet_timing_budget.
 destruct(fst(cfg_source_inputs_work input_conversion_invocation p m))as[input| |];
 destruct(fst(cfg_decode_packet_work input_conversion_invocation c))as[packet| |];
 try timing_transport_zero.
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(cfg_work_within_work limits(cfg_packet_certificate packet)));[|timing_transport_zero].
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(cfg_source_binding_work input m packet));[|timing_transport_zero].
 cbn [snd consumer_timing_cost consumer_validation];apply cfg_finite_timing_cost_bound.
Qed.
Print Assumptions cfg_source_bytes_timing_cost_bound.
Theorem cfg_source_lr_bytes_timing_cost_bound prices limits p m c :
 consumer_timing_cost prices(snd(cfg_source_lr_diagnostic_bytes_work limits p m c))<=
 cfg_lr_packet_timing_budget prices c.
Proof.
 unfold cfg_source_lr_diagnostic_bytes_work;cbn zeta.
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(budget_documents_work limits p m c));[|timing_transport_zero].
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 unfold cfg_lr_packet_timing_budget.
 destruct(fst(cfg_source_lr_inputs_work input_conversion_invocation p m))as[[input [theta rho]]| |];
 destruct(fst(cfg_lr_decode_packet_work input_conversion_invocation c))as[packet| |];
 try timing_transport_zero.
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(cfg_work_within_work limits(cfg_packet_certificate packet)));[|timing_transport_zero].
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(cfg_source_binding_work input m packet));[|timing_transport_zero].
 cbn [snd consumer_timing_cost consumer_validation];apply cfg_lr_diagnostic_timing_cost_bound.
Qed.
Print Assumptions cfg_source_lr_bytes_timing_cost_bound.
Theorem memory_source_bytes_timing_cost_bound prices limits p m c :
 consumer_timing_cost prices(snd(memory_source_diagnostic_bytes_work limits p m c))<=
 memory_packet_timing_budget prices c.
Proof.
 unfold memory_source_diagnostic_bytes_work;cbn zeta.
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(budget_documents_work limits p m c));[|timing_transport_zero].
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 unfold memory_packet_timing_budget.
 destruct(fst(memory_source_inputs_work input_conversion_invocation p m))as[input| |];
 destruct(fst(memory_decode_packet_work input_conversion_invocation c))as[packet| |];
 try timing_transport_zero.
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(memory_work_within_work limits(memory_packet_certificate packet)));[|timing_transport_zero].
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(memory_source_binding_work input m packet));[|timing_transport_zero].
 cbn [snd consumer_timing_cost consumer_validation];apply memory_finite_timing_cost_bound.
Qed.
Print Assumptions memory_source_bytes_timing_cost_bound.
Theorem memory_source_lr_bytes_timing_cost_bound prices limits p m c :
 consumer_timing_cost prices(snd(memory_source_lr_diagnostic_bytes_work limits p m c))<=
 memory_lr_packet_timing_budget prices c.
Proof.
 unfold memory_source_lr_diagnostic_bytes_work;cbn zeta.
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(budget_documents_work limits p m c));[|timing_transport_zero].
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 unfold memory_lr_packet_timing_budget.
 destruct(fst(memory_source_lr_inputs_work input_conversion_invocation p m))as[[input [theta rho]]| |];
 destruct(fst(memory_lr_decode_packet_work input_conversion_invocation c))as[packet| |];
 try timing_transport_zero.
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(memory_work_within_work limits(memory_packet_certificate packet)));[|timing_transport_zero].
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(memory_source_binding_work input m packet));[|timing_transport_zero].
 cbn [snd consumer_timing_cost consumer_validation];apply memory_lr_diagnostic_timing_cost_bound.
Qed.
Print Assumptions memory_source_lr_bytes_timing_cost_bound.
