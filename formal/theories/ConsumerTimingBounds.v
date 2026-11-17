(* SPDX-License-Identifier: BSD-3-Clause
   Timing-domain costs composed with the existing whole-consumer structural
   and invariant-cost bounds. Arithmetic bit costs and F(source) are separate. *)
From Stdlib Require Import List String Arith Lia.
From WcetProof Require Import TimingValidationCosts TimingByteCosts TimingSourceCosts
 ConsumerPricedBounds ConsumerByteBounds ConsumerSourceBounds InvariantByteCosts
 CfgDiagnosticBytes MemoryPipelineDiagnosticBytes LRDiagnostic CfgAssemblyCheck MemoryAssemblyCheck.
Local Open Scope nat_scope.
Theorem cfg_whole_timing_priced_bound pp vp tp limits p m c :
 consumer_all_priced_units pp vp tp(snd(cfg_diagnostic_bytes_work limits p m c))<=
 29*String.length p+25*String.length m+306*String.length c+545+cfg_decoded_validation_budget p m c+
 cfg_packet_invariant_budget pp vp c+cfg_packet_timing_budget tp c.
Proof.
 pose proof(cfg_whole_priced_bound pp vp limits p m c)as Hprevious.
 pose proof(cfg_bytes_timing_cost_bound tp limits p m c)as Htiming.
 unfold consumer_all_priced_units;lia.
Qed.
Print Assumptions cfg_whole_timing_priced_bound.
Theorem cfg_lr_whole_timing_priced_bound pp vp tp limits p m c :
 consumer_all_priced_units pp vp tp(snd(cfg_lr_diagnostic_bytes_work limits p m c))<=
 29*String.length p+25*String.length m+306*String.length c+545+cfg_lr_decoded_validation_budget p m c+
 cfg_lr_packet_invariant_budget pp vp c+cfg_lr_packet_timing_budget tp c.
Proof.
 pose proof(cfg_lr_whole_priced_bound pp vp limits p m c)as Hprevious.
 pose proof(cfg_lr_bytes_timing_cost_bound tp limits p m c)as Htiming.
 unfold consumer_all_priced_units;lia.
Qed.
Print Assumptions cfg_lr_whole_timing_priced_bound.
Theorem cfg_source_whole_timing_priced_bound pp vp tp limits p m c :
 consumer_all_priced_units pp vp tp(snd(cfg_source_diagnostic_bytes_work limits p m c))<=
 String.length p+25*String.length m+306*String.length c+522+cfg_source_decoded_validation_budget p m c+
 cfg_packet_invariant_budget pp vp c+cfg_packet_timing_budget tp c.
Proof.
 pose proof(cfg_source_whole_priced_bound pp vp limits p m c)as Hprevious.
 pose proof(cfg_source_bytes_timing_cost_bound tp limits p m c)as Htiming.
 unfold consumer_all_priced_units;lia.
Qed.
Print Assumptions cfg_source_whole_timing_priced_bound.
Theorem cfg_source_lr_whole_timing_priced_bound pp vp tp limits p m c :
 consumer_all_priced_units pp vp tp(snd(cfg_source_lr_diagnostic_bytes_work limits p m c))<=
 String.length p+25*String.length m+306*String.length c+522+cfg_source_lr_decoded_validation_budget p m c+
 cfg_lr_packet_invariant_budget pp vp c+cfg_lr_packet_timing_budget tp c.
Proof.
 pose proof(cfg_source_lr_whole_priced_bound pp vp limits p m c)as Hprevious.
 pose proof(cfg_source_lr_bytes_timing_cost_bound tp limits p m c)as Htiming.
 unfold consumer_all_priced_units;lia.
Qed.
Print Assumptions cfg_source_lr_whole_timing_priced_bound.
Theorem memory_whole_timing_priced_bound pp vp tp limits p m c :
 consumer_all_priced_units pp vp tp(snd(memory_diagnostic_bytes_work limits p m c))<=
 29*String.length p+25*String.length m+306*String.length c+545+memory_decoded_validation_budget p m c+
 memory_packet_invariant_budget pp vp c+memory_packet_timing_budget tp c.
Proof.
 pose proof(memory_whole_priced_bound pp vp limits p m c)as Hprevious.
 pose proof(memory_bytes_timing_cost_bound tp limits p m c)as Htiming.
 unfold consumer_all_priced_units;lia.
Qed.
Print Assumptions memory_whole_timing_priced_bound.
Theorem memory_lr_whole_timing_priced_bound pp vp tp limits p m c :
 consumer_all_priced_units pp vp tp(snd(memory_lr_diagnostic_bytes_work limits p m c))<=
 29*String.length p+25*String.length m+306*String.length c+545+memory_lr_decoded_validation_budget p m c+
 memory_lr_packet_invariant_budget pp vp c+memory_lr_packet_timing_budget tp c.
Proof.
 pose proof(memory_lr_whole_priced_bound pp vp limits p m c)as Hprevious.
 pose proof(memory_lr_bytes_timing_cost_bound tp limits p m c)as Htiming.
 unfold consumer_all_priced_units;lia.
Qed.
Print Assumptions memory_lr_whole_timing_priced_bound.
Theorem memory_source_whole_timing_priced_bound pp vp tp limits p m c :
 consumer_all_priced_units pp vp tp(snd(memory_source_diagnostic_bytes_work limits p m c))<=
 String.length p+25*String.length m+306*String.length c+522+memory_source_decoded_validation_budget p m c+
 memory_packet_invariant_budget pp vp c+memory_packet_timing_budget tp c.
Proof.
 pose proof(memory_source_whole_priced_bound pp vp limits p m c)as Hprevious.
 pose proof(memory_source_bytes_timing_cost_bound tp limits p m c)as Htiming.
 unfold consumer_all_priced_units;lia.
Qed.
Print Assumptions memory_source_whole_timing_priced_bound.
Theorem memory_source_lr_whole_timing_priced_bound pp vp tp limits p m c :
 consumer_all_priced_units pp vp tp(snd(memory_source_lr_diagnostic_bytes_work limits p m c))<=
 String.length p+25*String.length m+306*String.length c+522+memory_source_lr_decoded_validation_budget p m c+
 memory_lr_packet_invariant_budget pp vp c+memory_lr_packet_timing_budget tp c.
Proof.
 pose proof(memory_source_lr_whole_priced_bound pp vp limits p m c)as Hprevious.
 pose proof(memory_source_lr_bytes_timing_cost_bound tp limits p m c)as Htiming.
 unfold consumer_all_priced_units;lia.
Qed.
Print Assumptions memory_source_lr_whole_timing_priced_bound.
