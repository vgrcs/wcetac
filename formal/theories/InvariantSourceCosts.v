(* SPDX-License-Identifier: BSD-3-Clause
   Assembly entry points retain the same invariant prices after verified
   loading. Frontend cost F(source) remains separate. *)
From Stdlib Require Import List String Arith Lia.
From WcetProof Require Import InvariantByteCosts InvariantFiniteCosts InvariantLRCosts
 ValidationCostModel ConsumerWork ValidationWork CfgAssemblyCheck MemoryAssemblyCheck
 CfgDiagnosticBytes MemoryPipelineDiagnosticBytes LRDiagnostic CfgValidationWork MemoryValidationWork
 WireInputWork WireConsumerPacketWork BudgetScanWork CertificateBudgetWork NumericInputWire
 CfgBoundWire MemoryPipelineBoundWire CfgBudget MemoryPipelineBudget SourceInputWork SourceBindingWork.
Local Open Scope nat_scope.
Theorem cfg_source_bytes_invariant_cost_bound pp vp limits p m c :
 consumer_invariant_cost pp vp(snd(cfg_source_diagnostic_bytes_work limits p m c))<=
 cfg_packet_invariant_budget pp vp c.
Proof.
 unfold cfg_source_diagnostic_bytes_work;cbn zeta.
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(budget_documents_work limits p m c));[|invariant_transport_zero].
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 unfold cfg_packet_invariant_budget.
 destruct(fst(cfg_source_inputs_work input_conversion_invocation p m))as[input| |];
 destruct(fst(cfg_decode_packet_work input_conversion_invocation c))as[packet| |];
 try invariant_transport_zero.
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(cfg_work_within_work limits(cfg_packet_certificate packet)));[|invariant_transport_zero].
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(cfg_source_binding_work input m packet));[|invariant_transport_zero].
 cbn [snd consumer_invariant_cost consumer_validation];apply cfg_finite_invariant_cost_bound.
Qed.
Print Assumptions cfg_source_bytes_invariant_cost_bound.
Theorem cfg_source_lr_bytes_invariant_cost_bound pp vp limits p m c :
 consumer_invariant_cost pp vp(snd(cfg_source_lr_diagnostic_bytes_work limits p m c))<=
 cfg_lr_packet_invariant_budget pp vp c.
Proof.
 unfold cfg_source_lr_diagnostic_bytes_work;cbn zeta.
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(budget_documents_work limits p m c));[|invariant_transport_zero].
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 unfold cfg_lr_packet_invariant_budget.
 destruct(fst(cfg_source_lr_inputs_work input_conversion_invocation p m))as[[input [theta rho]]| |];
 destruct(fst(cfg_lr_decode_packet_work input_conversion_invocation c))as[packet| |];
 try invariant_transport_zero.
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(cfg_work_within_work limits(cfg_packet_certificate packet)));[|invariant_transport_zero].
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(cfg_source_binding_work input m packet));[|invariant_transport_zero].
 cbn [snd consumer_invariant_cost consumer_validation];apply cfg_lr_diagnostic_invariant_cost_bound.
Qed.
Print Assumptions cfg_source_lr_bytes_invariant_cost_bound.
Theorem memory_source_bytes_invariant_cost_bound pp vp limits p m c :
 consumer_invariant_cost pp vp(snd(memory_source_diagnostic_bytes_work limits p m c))<=
 memory_packet_invariant_budget pp vp c.
Proof.
 unfold memory_source_diagnostic_bytes_work;cbn zeta.
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(budget_documents_work limits p m c));[|invariant_transport_zero].
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 unfold memory_packet_invariant_budget.
 destruct(fst(memory_source_inputs_work input_conversion_invocation p m))as[input| |];
 destruct(fst(memory_decode_packet_work input_conversion_invocation c))as[packet| |];
 try invariant_transport_zero.
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(memory_work_within_work limits(memory_packet_certificate packet)));[|invariant_transport_zero].
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(memory_source_binding_work input m packet));[|invariant_transport_zero].
 cbn [snd consumer_invariant_cost consumer_validation];apply memory_finite_invariant_cost_bound.
Qed.
Print Assumptions memory_source_bytes_invariant_cost_bound.
Theorem memory_source_lr_bytes_invariant_cost_bound pp vp limits p m c :
 consumer_invariant_cost pp vp(snd(memory_source_lr_diagnostic_bytes_work limits p m c))<=
 memory_lr_packet_invariant_budget pp vp c.
Proof.
 unfold memory_source_lr_diagnostic_bytes_work;cbn zeta.
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(budget_documents_work limits p m c));[|invariant_transport_zero].
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 unfold memory_lr_packet_invariant_budget.
 destruct(fst(memory_source_lr_inputs_work input_conversion_invocation p m))as[[input [theta rho]]| |];
 destruct(fst(memory_lr_decode_packet_work input_conversion_invocation c))as[packet| |];
 try invariant_transport_zero.
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(memory_work_within_work limits(memory_packet_certificate packet)));[|invariant_transport_zero].
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(memory_source_binding_work input m packet));[|invariant_transport_zero].
 cbn [snd consumer_invariant_cost consumer_validation];apply memory_lr_diagnostic_invariant_cost_bound.
Qed.
Print Assumptions memory_source_lr_bytes_invariant_cost_bound.
