(* SPDX-License-Identifier: BSD-3-Clause
   Uniform transport budgets. Integer conversion invocations are explicit;
   their arithmetic implementation costs and admission internals are separate. *)
From Stdlib Require Import List String Arith Lia.
From WcetProof Require Import Wire WireIntegerWork WireInputWork WireConsumerPacketWork
 WireConsumerBindingWork BudgetScanWork.
Local Open Scope nat_scope.
Definition input_transport_budget convert p m :=
 19*String.length p+15*String.length m+69+
 wire_conversion_work convert(wire_words p nil)+wire_conversion_work convert(wire_words m nil).
Definition packet_transport_budget convert c :=
 304*String.length c+463+wire_conversion_work convert(wire_words c nil).
Definition binding_transport_budget convert p m :=
 7*(String.length p+String.length m)+8+
 wire_conversion_work convert(wire_words p nil)+wire_conversion_work convert(wire_words m nil).
Definition consumer_transport_budget p m c :=
 27*String.length p+23*String.length m+305*String.length c+545+
 2*wire_conversion_work input_conversion_invocation(wire_words p nil)+
 2*wire_conversion_work input_conversion_invocation(wire_words m nil)+
 wire_conversion_work input_conversion_invocation(wire_words c nil).
Lemma consumer_transport_sum p m c :
 String.length p+String.length m+String.length c+5+
 input_transport_budget input_conversion_invocation p m+
 packet_transport_budget input_conversion_invocation c+
 binding_transport_budget input_conversion_invocation p m=consumer_transport_budget p m c.
Proof. unfold input_transport_budget,packet_transport_budget,binding_transport_budget,consumer_transport_budget;lia. Qed.
Theorem cfg_inputs_transport_bound convert p m :
 snd(cfg_decode_inputs_work convert p m)<=input_transport_budget convert p m.
Proof.
 pose proof(cfg_decode_program_work_bound convert p).
 pose proof(cfg_decode_model_work_bound convert m).
 unfold cfg_decode_inputs_work,input_transport_budget;cbn [snd];lia.
Qed.
Theorem cfg_packet_transport_bound convert c :
 snd(cfg_decode_packet_work convert c)<=packet_transport_budget convert c.
Proof. pose proof(cfg_decode_packet_work_bound convert c);unfold packet_transport_budget;lia. Qed.
Theorem memory_inputs_transport_bound convert p m :
 snd(memory_decode_inputs_work convert p m)<=input_transport_budget convert p m.
Proof.
 pose proof(memory_decode_program_work_bound convert p).
 pose proof(memory_decode_model_work_bound convert m).
 unfold memory_decode_inputs_work,input_transport_budget;cbn [snd];lia.
Qed.
Theorem memory_packet_transport_bound convert c :
 snd(memory_decode_packet_work convert c)<=packet_transport_budget convert c.
Proof. pose proof(memory_decode_packet_work_bound convert c);unfold packet_transport_budget;lia. Qed.
Theorem cfg_lr_inputs_transport_bound convert p m :
 snd(cfg_lr_decode_inputs_work convert p m)<=input_transport_budget convert p m.
Proof.
 pose proof(cfg_decode_program_work_bound convert p).
 pose proof(cfg_lr_decode_model_work_bound convert m).
 unfold cfg_lr_decode_inputs_work,input_transport_budget;cbn [snd];lia.
Qed.
Theorem cfg_lr_packet_transport_bound convert c :
 snd(cfg_lr_decode_packet_work convert c)<=packet_transport_budget convert c.
Proof. pose proof(cfg_lr_decode_packet_work_bound convert c);unfold packet_transport_budget;lia. Qed.
Theorem memory_lr_inputs_transport_bound convert p m :
 snd(memory_lr_decode_inputs_work convert p m)<=input_transport_budget convert p m.
Proof.
 pose proof(memory_decode_program_work_bound convert p).
 pose proof(memory_lr_decode_model_work_bound convert m).
 unfold memory_lr_decode_inputs_work,input_transport_budget;cbn [snd];lia.
Qed.
Theorem memory_lr_packet_transport_bound convert c :
 snd(memory_lr_decode_packet_work convert c)<=packet_transport_budget convert c.
Proof. pose proof(memory_lr_decode_packet_work_bound convert c);unfold packet_transport_budget;lia. Qed.
