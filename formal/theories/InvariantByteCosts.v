(* SPDX-License-Identifier: BSD-3-Clause
   Weighted invariant costs on typed byte consumers, including malformed
   transport, limits, model binding and the LR diagnostic fallback. *)
From Stdlib Require Import List String Arith Lia.
From WcetProof Require Import InvariantFiniteCosts InvariantLRCosts ValidationCostModel
 ConsumerWork ValidationWork CfgDiagnosticBytes MemoryPipelineDiagnosticBytes LRDiagnostic
 CfgValidationWork MemoryValidationWork WireInputWork WireConsumerPacketWork
 WireConsumerBindingWork BudgetScanWork CertificateBudgetWork NumericInputWire
 CfgBoundWire MemoryPipelineBoundWire CfgBudget MemoryPipelineBudget.
Local Open Scope nat_scope.
Definition consumer_invariant_cost pp vp w :=validation_invariant_cost pp vp(consumer_validation w).
Lemma consumer_invariant_charge pp vp A work (result:A*consumer_work) :
 consumer_invariant_cost pp vp(snd(consumer_charge work result))=
 consumer_invariant_cost pp vp work+consumer_invariant_cost pp vp(snd result).
Proof. apply validation_invariant_cost_add. Qed.
Lemma consumer_plain_invariant_cost pp vp a b c d :
 consumer_invariant_cost pp vp(ConsumerWork a b c d validation_zero)=0.
Proof. apply validation_plain_cost. Qed.
Ltac invariant_transport_zero :=
 cbn [snd];unfold consumer_zero;rewrite consumer_plain_invariant_cost;apply Nat.le_0_l.
Definition cfg_packet_invariant_budget pp vp c :=
 match fst(cfg_decode_packet_work input_conversion_invocation c) with
 |NumericInputDecoded packet=>cfg_certificate_invariant_budget pp vp(cfg_packet_certificate packet)
 | _=>0 end.
Theorem cfg_bytes_invariant_cost_bound pp vp limits p m c :
 consumer_invariant_cost pp vp(snd(cfg_diagnostic_bytes_work limits p m c))<=
 cfg_packet_invariant_budget pp vp c.
Proof.
 unfold cfg_diagnostic_bytes_work;cbn zeta.
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(budget_documents_work limits p m c));[|invariant_transport_zero].
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 unfold cfg_packet_invariant_budget.
 destruct(fst(cfg_decode_inputs_work input_conversion_invocation p m))as[input| |];
 destruct(fst(cfg_decode_packet_work input_conversion_invocation c))as[packet| |];
 try invariant_transport_zero.
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(cfg_work_within_work limits(cfg_packet_certificate packet)));[|invariant_transport_zero].
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(cfg_packet_bound_work p m packet));[|invariant_transport_zero].
 cbn [snd consumer_invariant_cost consumer_validation];apply cfg_finite_invariant_cost_bound.
Qed.
Print Assumptions cfg_bytes_invariant_cost_bound.
Definition cfg_lr_packet_invariant_budget pp vp c :=
 match fst(cfg_lr_decode_packet_work input_conversion_invocation c) with
 |NumericInputDecoded packet=>2*cfg_certificate_invariant_budget pp vp(cfg_packet_certificate packet)
 | _=>0 end.
Theorem cfg_lr_bytes_invariant_cost_bound pp vp limits p m c :
 consumer_invariant_cost pp vp(snd(cfg_lr_diagnostic_bytes_work limits p m c))<=
 cfg_lr_packet_invariant_budget pp vp c.
Proof.
 unfold cfg_lr_diagnostic_bytes_work;cbn zeta.
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(budget_documents_work limits p m c));[|invariant_transport_zero].
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 unfold cfg_lr_packet_invariant_budget.
 destruct(fst(cfg_lr_decode_inputs_work input_conversion_invocation p m))as[[input [theta rho]]| |];
 destruct(fst(cfg_lr_decode_packet_work input_conversion_invocation c))as[packet| |];
 try invariant_transport_zero.
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(cfg_work_within_work limits(cfg_packet_certificate packet)));[|invariant_transport_zero].
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(cfg_packet_bound_work p m packet));[|invariant_transport_zero].
 cbn [snd consumer_invariant_cost consumer_validation];apply cfg_lr_diagnostic_invariant_cost_bound.
Qed.
Print Assumptions cfg_lr_bytes_invariant_cost_bound.
Definition memory_packet_invariant_budget pp vp c :=
 match fst(memory_decode_packet_work input_conversion_invocation c) with
 |NumericInputDecoded packet=>memory_certificate_invariant_budget pp vp(memory_packet_certificate packet)
 | _=>0 end.
Theorem memory_bytes_invariant_cost_bound pp vp limits p m c :
 consumer_invariant_cost pp vp(snd(memory_diagnostic_bytes_work limits p m c))<=
 memory_packet_invariant_budget pp vp c.
Proof.
 unfold memory_diagnostic_bytes_work;cbn zeta.
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(budget_documents_work limits p m c));[|invariant_transport_zero].
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 unfold memory_packet_invariant_budget.
 destruct(fst(memory_decode_inputs_work input_conversion_invocation p m))as[input| |];
 destruct(fst(memory_decode_packet_work input_conversion_invocation c))as[packet| |];
 try invariant_transport_zero.
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(memory_work_within_work limits(memory_packet_certificate packet)));[|invariant_transport_zero].
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(memory_packet_bound_work p m packet));[|invariant_transport_zero].
 cbn [snd consumer_invariant_cost consumer_validation];apply memory_finite_invariant_cost_bound.
Qed.
Print Assumptions memory_bytes_invariant_cost_bound.
Definition memory_lr_packet_invariant_budget pp vp c :=
 match fst(memory_lr_decode_packet_work input_conversion_invocation c) with
 |NumericInputDecoded packet=>2*memory_certificate_invariant_budget pp vp(memory_packet_certificate packet)
 | _=>0 end.
Theorem memory_lr_bytes_invariant_cost_bound pp vp limits p m c :
 consumer_invariant_cost pp vp(snd(memory_lr_diagnostic_bytes_work limits p m c))<=
 memory_lr_packet_invariant_budget pp vp c.
Proof.
 unfold memory_lr_diagnostic_bytes_work;cbn zeta.
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(budget_documents_work limits p m c));[|invariant_transport_zero].
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 unfold memory_lr_packet_invariant_budget.
 destruct(fst(memory_lr_decode_inputs_work input_conversion_invocation p m))as[[input [theta rho]]| |];
 destruct(fst(memory_lr_decode_packet_work input_conversion_invocation c))as[packet| |];
 try invariant_transport_zero.
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(memory_work_within_work limits(memory_packet_certificate packet)));[|invariant_transport_zero].
 rewrite consumer_invariant_charge,consumer_plain_invariant_cost;cbn [Nat.add].
 destruct(fst(memory_packet_bound_work p m packet));[|invariant_transport_zero].
 cbn [snd consumer_invariant_cost consumer_validation];apply memory_lr_diagnostic_invariant_cost_bound.
Qed.
Print Assumptions memory_lr_bytes_invariant_cost_bound.
