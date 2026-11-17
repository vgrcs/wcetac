(* SPDX-License-Identifier: BSD-3-Clause
   Weighted timing costs on typed byte consumers, including malformed
   transport, limits, model binding and the LR diagnostic fallback. *)
From Stdlib Require Import List String Arith Lia.
From WcetProof Require Import TimingFiniteCosts TimingValidationCosts
 ConsumerWork ValidationWork CfgDiagnosticBytes MemoryPipelineDiagnosticBytes LRDiagnostic
 CfgValidationWork MemoryValidationWork WireInputWork WireConsumerPacketWork
 WireConsumerBindingWork BudgetScanWork CertificateBudgetWork NumericInputWire
 CfgBoundWire MemoryPipelineBoundWire CfgBudget MemoryPipelineBudget.
Local Open Scope nat_scope.
Lemma consumer_timing_charge prices A work (result:A*consumer_work) :
 consumer_timing_cost prices(snd(consumer_charge work result))=
 consumer_timing_cost prices work+consumer_timing_cost prices(snd result).
Proof. apply validation_timing_cost_add. Qed.
Lemma consumer_plain_timing_cost prices a b c d :
 consumer_timing_cost prices(ConsumerWork a b c d validation_zero)=0.
Proof. apply validation_plain_timing_cost. Qed.
Ltac timing_transport_zero :=
 cbn [snd];unfold consumer_zero;rewrite consumer_plain_timing_cost;apply Nat.le_0_l.
Definition cfg_packet_timing_budget prices c :=
 match fst(cfg_decode_packet_work input_conversion_invocation c) with
 |NumericInputDecoded packet=>cfg_certificate_timing_budget prices(cfg_packet_certificate packet)
 | _=>0 end.
Theorem cfg_bytes_timing_cost_bound prices limits p m c :
 consumer_timing_cost prices(snd(cfg_diagnostic_bytes_work limits p m c))<=
 cfg_packet_timing_budget prices c.
Proof.
 unfold cfg_diagnostic_bytes_work;cbn zeta.
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(budget_documents_work limits p m c));[|timing_transport_zero].
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 unfold cfg_packet_timing_budget.
 destruct(fst(cfg_decode_inputs_work input_conversion_invocation p m))as[input| |];
 destruct(fst(cfg_decode_packet_work input_conversion_invocation c))as[packet| |];
 try timing_transport_zero.
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(cfg_work_within_work limits(cfg_packet_certificate packet)));[|timing_transport_zero].
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(cfg_packet_bound_work p m packet));[|timing_transport_zero].
 cbn [snd consumer_timing_cost consumer_validation];apply cfg_finite_timing_cost_bound.
Qed.
Print Assumptions cfg_bytes_timing_cost_bound.
Definition cfg_lr_packet_timing_budget prices c :=
 match fst(cfg_lr_decode_packet_work input_conversion_invocation c) with
 |NumericInputDecoded packet=>2*cfg_certificate_timing_budget prices(cfg_packet_certificate packet)
 | _=>0 end.
Theorem cfg_lr_bytes_timing_cost_bound prices limits p m c :
 consumer_timing_cost prices(snd(cfg_lr_diagnostic_bytes_work limits p m c))<=
 cfg_lr_packet_timing_budget prices c.
Proof.
 unfold cfg_lr_diagnostic_bytes_work;cbn zeta.
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(budget_documents_work limits p m c));[|timing_transport_zero].
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 unfold cfg_lr_packet_timing_budget.
 destruct(fst(cfg_lr_decode_inputs_work input_conversion_invocation p m))as[[input [theta rho]]| |];
 destruct(fst(cfg_lr_decode_packet_work input_conversion_invocation c))as[packet| |];
 try timing_transport_zero.
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(cfg_work_within_work limits(cfg_packet_certificate packet)));[|timing_transport_zero].
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(cfg_packet_bound_work p m packet));[|timing_transport_zero].
 cbn [snd consumer_timing_cost consumer_validation];apply cfg_lr_diagnostic_timing_cost_bound.
Qed.
Print Assumptions cfg_lr_bytes_timing_cost_bound.
Definition memory_packet_timing_budget prices c :=
 match fst(memory_decode_packet_work input_conversion_invocation c) with
 |NumericInputDecoded packet=>memory_certificate_timing_budget prices(memory_packet_certificate packet)
 | _=>0 end.
Theorem memory_bytes_timing_cost_bound prices limits p m c :
 consumer_timing_cost prices(snd(memory_diagnostic_bytes_work limits p m c))<=
 memory_packet_timing_budget prices c.
Proof.
 unfold memory_diagnostic_bytes_work;cbn zeta.
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(budget_documents_work limits p m c));[|timing_transport_zero].
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 unfold memory_packet_timing_budget.
 destruct(fst(memory_decode_inputs_work input_conversion_invocation p m))as[input| |];
 destruct(fst(memory_decode_packet_work input_conversion_invocation c))as[packet| |];
 try timing_transport_zero.
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(memory_work_within_work limits(memory_packet_certificate packet)));[|timing_transport_zero].
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(memory_packet_bound_work p m packet));[|timing_transport_zero].
 cbn [snd consumer_timing_cost consumer_validation];apply memory_finite_timing_cost_bound.
Qed.
Print Assumptions memory_bytes_timing_cost_bound.
Definition memory_lr_packet_timing_budget prices c :=
 match fst(memory_lr_decode_packet_work input_conversion_invocation c) with
 |NumericInputDecoded packet=>2*memory_certificate_timing_budget prices(memory_packet_certificate packet)
 | _=>0 end.
Theorem memory_lr_bytes_timing_cost_bound prices limits p m c :
 consumer_timing_cost prices(snd(memory_lr_diagnostic_bytes_work limits p m c))<=
 memory_lr_packet_timing_budget prices c.
Proof.
 unfold memory_lr_diagnostic_bytes_work;cbn zeta.
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(budget_documents_work limits p m c));[|timing_transport_zero].
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 unfold memory_lr_packet_timing_budget.
 destruct(fst(memory_lr_decode_inputs_work input_conversion_invocation p m))as[[input [theta rho]]| |];
 destruct(fst(memory_lr_decode_packet_work input_conversion_invocation c))as[packet| |];
 try timing_transport_zero.
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(memory_work_within_work limits(memory_packet_certificate packet)));[|timing_transport_zero].
 rewrite consumer_timing_charge,consumer_plain_timing_cost;cbn [Nat.add].
 destruct(fst(memory_packet_bound_work p m packet));[|timing_transport_zero].
 cbn [snd consumer_timing_cost consumer_validation];apply memory_lr_diagnostic_timing_cost_bound.
Qed.
Print Assumptions memory_lr_bytes_timing_cost_bound.
