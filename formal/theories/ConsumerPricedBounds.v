(* SPDX-License-Identifier: BSD-3-Clause
   Whole-consumer retained operations plus separately priced invariant calls.
   Other domain callbacks, F(source), arithmetic bit costs and runtime I/O are
   still separate: these theorems do not claim an OCaml wall-clock bound. *)
From Stdlib Require Import List String Arith Lia.
From WcetProof Require Import ConsumerWork ConsumerOperationBounds ConsumerByteBounds
 ConsumerSourceBounds ValidationCostModel InvariantByteCosts InvariantSourceCosts
 CfgDiagnosticBytes MemoryPipelineDiagnosticBytes LRDiagnostic CfgAssemblyCheck MemoryAssemblyCheck.
Local Open Scope nat_scope.
Theorem cfg_whole_priced_bound pp vp limits p m c :
 consumer_priced_units pp vp(snd(cfg_diagnostic_bytes_work limits p m c))<=
 29*String.length p+25*String.length m+306*String.length c+545+cfg_decoded_validation_budget p m c+
 cfg_packet_invariant_budget pp vp c.
Proof.
 pose proof(cfg_whole_retained_bound limits p m c)as Hstructural.
 pose proof(cfg_bytes_invariant_cost_bound pp vp limits p m c)as Hinvariant.
 unfold consumer_priced_units,consumer_invariant_cost in *;lia.
Qed.
Print Assumptions cfg_whole_priced_bound.
Theorem cfg_lr_whole_priced_bound pp vp limits p m c :
 consumer_priced_units pp vp(snd(cfg_lr_diagnostic_bytes_work limits p m c))<=
 29*String.length p+25*String.length m+306*String.length c+545+cfg_lr_decoded_validation_budget p m c+
 cfg_lr_packet_invariant_budget pp vp c.
Proof.
 pose proof(cfg_lr_whole_retained_bound limits p m c)as Hstructural.
 pose proof(cfg_lr_bytes_invariant_cost_bound pp vp limits p m c)as Hinvariant.
 unfold consumer_priced_units,consumer_invariant_cost in *;lia.
Qed.
Print Assumptions cfg_lr_whole_priced_bound.
Theorem cfg_source_whole_priced_bound pp vp limits p m c :
 consumer_priced_units pp vp(snd(cfg_source_diagnostic_bytes_work limits p m c))<=
 String.length p+25*String.length m+306*String.length c+522+cfg_source_decoded_validation_budget p m c+
 cfg_packet_invariant_budget pp vp c.
Proof.
 pose proof(cfg_source_whole_retained_bound limits p m c)as Hstructural.
 pose proof(cfg_source_bytes_invariant_cost_bound pp vp limits p m c)as Hinvariant.
 unfold consumer_priced_units,consumer_invariant_cost in *;lia.
Qed.
Print Assumptions cfg_source_whole_priced_bound.
Theorem cfg_source_lr_whole_priced_bound pp vp limits p m c :
 consumer_priced_units pp vp(snd(cfg_source_lr_diagnostic_bytes_work limits p m c))<=
 String.length p+25*String.length m+306*String.length c+522+cfg_source_lr_decoded_validation_budget p m c+
 cfg_lr_packet_invariant_budget pp vp c.
Proof.
 pose proof(cfg_source_lr_whole_retained_bound limits p m c)as Hstructural.
 pose proof(cfg_source_lr_bytes_invariant_cost_bound pp vp limits p m c)as Hinvariant.
 unfold consumer_priced_units,consumer_invariant_cost in *;lia.
Qed.
Print Assumptions cfg_source_lr_whole_priced_bound.
Theorem memory_whole_priced_bound pp vp limits p m c :
 consumer_priced_units pp vp(snd(memory_diagnostic_bytes_work limits p m c))<=
 29*String.length p+25*String.length m+306*String.length c+545+memory_decoded_validation_budget p m c+
 memory_packet_invariant_budget pp vp c.
Proof.
 pose proof(memory_whole_retained_bound limits p m c)as Hstructural.
 pose proof(memory_bytes_invariant_cost_bound pp vp limits p m c)as Hinvariant.
 unfold consumer_priced_units,consumer_invariant_cost in *;lia.
Qed.
Print Assumptions memory_whole_priced_bound.
Theorem memory_lr_whole_priced_bound pp vp limits p m c :
 consumer_priced_units pp vp(snd(memory_lr_diagnostic_bytes_work limits p m c))<=
 29*String.length p+25*String.length m+306*String.length c+545+memory_lr_decoded_validation_budget p m c+
 memory_lr_packet_invariant_budget pp vp c.
Proof.
 pose proof(memory_lr_whole_retained_bound limits p m c)as Hstructural.
 pose proof(memory_lr_bytes_invariant_cost_bound pp vp limits p m c)as Hinvariant.
 unfold consumer_priced_units,consumer_invariant_cost in *;lia.
Qed.
Print Assumptions memory_lr_whole_priced_bound.
Theorem memory_source_whole_priced_bound pp vp limits p m c :
 consumer_priced_units pp vp(snd(memory_source_diagnostic_bytes_work limits p m c))<=
 String.length p+25*String.length m+306*String.length c+522+memory_source_decoded_validation_budget p m c+
 memory_packet_invariant_budget pp vp c.
Proof.
 pose proof(memory_source_whole_retained_bound limits p m c)as Hstructural.
 pose proof(memory_source_bytes_invariant_cost_bound pp vp limits p m c)as Hinvariant.
 unfold consumer_priced_units,consumer_invariant_cost in *;lia.
Qed.
Print Assumptions memory_source_whole_priced_bound.
Theorem memory_source_lr_whole_priced_bound pp vp limits p m c :
 consumer_priced_units pp vp(snd(memory_source_lr_diagnostic_bytes_work limits p m c))<=
 String.length p+25*String.length m+306*String.length c+522+memory_source_lr_decoded_validation_budget p m c+
 memory_lr_packet_invariant_budget pp vp c.
Proof.
 pose proof(memory_source_lr_whole_retained_bound limits p m c)as Hstructural.
 pose proof(memory_source_lr_bytes_invariant_cost_bound pp vp limits p m c)as Hinvariant.
 unfold consumer_priced_units,consumer_invariant_cost in *;lia.
Qed.
Print Assumptions memory_source_lr_whole_priced_bound.
