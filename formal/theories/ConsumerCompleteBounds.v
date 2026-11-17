(* SPDX-License-Identifier: BSD-3-Clause
   Whole-consumer bounds for all exposed local/LR and typed/source profiles.
   Prices describe domain-operation costs separately from arithmetic bit costs.
   F(source) and I/O remain external to the byte-consumer model. *)
From Stdlib Require Import List String Arith Lia.
From WcetProof Require Import ConsumerCompleteCosts ConsumerTimingBounds
 ConsumerOperationBounds ConsumerByteBounds ConsumerSourceBounds
 InvariantByteCosts TimingByteCosts TimingSourceCosts
 CfgDiagnosticBytes MemoryPipelineDiagnosticBytes LRDiagnostic
 CfgAssemblyCheck MemoryAssemblyCheck.
Local Open Scope nat_scope.
Theorem cfg_whole_complete_bound pp vp tp cp ap limits p m c :
 consumer_complete_units pp vp tp cp ap(snd(cfg_diagnostic_bytes_work limits p m c))<=
 (1+cp+ap)*(29*String.length p+25*String.length m+306*String.length c+545+cfg_decoded_validation_budget p m c)+
 (cfg_packet_invariant_budget pp vp c+cfg_packet_timing_budget tp c).
Proof.
 apply consumer_complete_lift.
 - apply cfg_whole_retained_bound.
 - pose proof(cfg_whole_timing_priced_bound pp vp tp limits p m c);lia.
Qed.
Print Assumptions cfg_whole_complete_bound.
Theorem cfg_lr_whole_complete_bound pp vp tp cp ap limits p m c :
 consumer_complete_units pp vp tp cp ap(snd(cfg_lr_diagnostic_bytes_work limits p m c))<=
 (1+cp+ap)*(29*String.length p+25*String.length m+306*String.length c+545+cfg_lr_decoded_validation_budget p m c)+
 (cfg_lr_packet_invariant_budget pp vp c+cfg_lr_packet_timing_budget tp c).
Proof.
 apply consumer_complete_lift.
 - apply cfg_lr_whole_retained_bound.
 - pose proof(cfg_lr_whole_timing_priced_bound pp vp tp limits p m c);lia.
Qed.
Print Assumptions cfg_lr_whole_complete_bound.
Theorem cfg_source_whole_complete_bound pp vp tp cp ap limits p m c :
 consumer_complete_units pp vp tp cp ap(snd(cfg_source_diagnostic_bytes_work limits p m c))<=
 (1+cp+ap)*(String.length p+25*String.length m+306*String.length c+522+cfg_source_decoded_validation_budget p m c)+
 (cfg_packet_invariant_budget pp vp c+cfg_packet_timing_budget tp c).
Proof.
 apply consumer_complete_lift.
 - apply cfg_source_whole_retained_bound.
 - pose proof(cfg_source_whole_timing_priced_bound pp vp tp limits p m c);lia.
Qed.
Print Assumptions cfg_source_whole_complete_bound.
Theorem cfg_source_lr_whole_complete_bound pp vp tp cp ap limits p m c :
 consumer_complete_units pp vp tp cp ap(snd(cfg_source_lr_diagnostic_bytes_work limits p m c))<=
 (1+cp+ap)*(String.length p+25*String.length m+306*String.length c+522+cfg_source_lr_decoded_validation_budget p m c)+
 (cfg_lr_packet_invariant_budget pp vp c+cfg_lr_packet_timing_budget tp c).
Proof.
 apply consumer_complete_lift.
 - apply cfg_source_lr_whole_retained_bound.
 - pose proof(cfg_source_lr_whole_timing_priced_bound pp vp tp limits p m c);lia.
Qed.
Print Assumptions cfg_source_lr_whole_complete_bound.
Theorem memory_whole_complete_bound pp vp tp cp ap limits p m c :
 consumer_complete_units pp vp tp cp ap(snd(memory_diagnostic_bytes_work limits p m c))<=
 (1+cp+ap)*(29*String.length p+25*String.length m+306*String.length c+545+memory_decoded_validation_budget p m c)+
 (memory_packet_invariant_budget pp vp c+memory_packet_timing_budget tp c).
Proof.
 apply consumer_complete_lift.
 - apply memory_whole_retained_bound.
 - pose proof(memory_whole_timing_priced_bound pp vp tp limits p m c);lia.
Qed.
Print Assumptions memory_whole_complete_bound.
Theorem memory_lr_whole_complete_bound pp vp tp cp ap limits p m c :
 consumer_complete_units pp vp tp cp ap(snd(memory_lr_diagnostic_bytes_work limits p m c))<=
 (1+cp+ap)*(29*String.length p+25*String.length m+306*String.length c+545+memory_lr_decoded_validation_budget p m c)+
 (memory_lr_packet_invariant_budget pp vp c+memory_lr_packet_timing_budget tp c).
Proof.
 apply consumer_complete_lift.
 - apply memory_lr_whole_retained_bound.
 - pose proof(memory_lr_whole_timing_priced_bound pp vp tp limits p m c);lia.
Qed.
Print Assumptions memory_lr_whole_complete_bound.
Theorem memory_source_whole_complete_bound pp vp tp cp ap limits p m c :
 consumer_complete_units pp vp tp cp ap(snd(memory_source_diagnostic_bytes_work limits p m c))<=
 (1+cp+ap)*(String.length p+25*String.length m+306*String.length c+522+memory_source_decoded_validation_budget p m c)+
 (memory_packet_invariant_budget pp vp c+memory_packet_timing_budget tp c).
Proof.
 apply consumer_complete_lift.
 - apply memory_source_whole_retained_bound.
 - pose proof(memory_source_whole_timing_priced_bound pp vp tp limits p m c);lia.
Qed.
Print Assumptions memory_source_whole_complete_bound.
Theorem memory_source_lr_whole_complete_bound pp vp tp cp ap limits p m c :
 consumer_complete_units pp vp tp cp ap(snd(memory_source_lr_diagnostic_bytes_work limits p m c))<=
 (1+cp+ap)*(String.length p+25*String.length m+306*String.length c+522+memory_source_lr_decoded_validation_budget p m c)+
 (memory_lr_packet_invariant_budget pp vp c+memory_lr_packet_timing_budget tp c).
Proof.
 apply consumer_complete_lift.
 - apply memory_source_lr_whole_retained_bound.
 - pose proof(memory_source_lr_whole_timing_priced_bound pp vp tp limits p m c);lia.
Qed.
Print Assumptions memory_source_lr_whole_complete_bound.
