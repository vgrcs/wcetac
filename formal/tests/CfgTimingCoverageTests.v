(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List QArith.
From WcetProof Require Import MachineRoundCore CollectingTimedRound LocalRoundTiming
 CfgCollecting CfgLocalClosure CfgLocalTiming CfgCheckedInvariant CfgTimingCoverage
 CfgCollectingTests CfgCheckedInvariantTests.
Import ListNotations.
Definition cfg_first_timing_labels :=
 option_map (map snd) (cfg_local_timing_successors cfg_demo (cfg_local_entry cfg_demo)).
Example cfg_uncertain_fetch_preserves_hit_and_miss :
 cfg_first_timing_labels=Some [LocalCacheHit;LocalCacheMiss].
Proof. vm_compute; reflexivity. Qed.
Example cfg_timing_labels_preserve_successors :
 option_map (map (fun output=>Some (fst output)))
 (cfg_local_timing_successors cfg_demo (cfg_local_entry cfg_demo))=
 cfg_local_successors cfg_demo (cfg_local_entry cfg_demo).
Proof. apply cfg_timing_successor_projection. Qed.
Example cfg_miss_charge_is_not_hit_charge :
 local_round_charge 7 LocalCacheHit==1 /\ local_round_charge 7 LocalCacheMiss==7.
Proof. vm_compute; auto. Qed.
Theorem cfg_countdown_first_update_timing_covered n outputs delay clock label events after finish :
 (1<=n<=3)%Z ->
 acfg_prepare (cfg_local_program cfg_demo) (cfg_local_model cfg_demo)
 (fst (cfg_local_entry cfg_demo))
 (CollectingFinite.collecting_finite_core_meaning (snd (cfg_local_entry cfg_demo)))=RoundCoreSuccess outputs ->
 cfg_completed_update (cfg_local_program cfg_demo) (cfg_local_model cfg_demo) delay
 (cfg_entry_state n,cfg_entry_core n) clock label events after finish ->
 exists output, In output outputs /\
 cfg_normalized_gamma (cfg_timing_annotation cfg_demo output) after /\
 collecting_prepared_label (snd output)=label /\
 (finish-clock<=local_round_charge delay (collecting_prepared_label (snd output)))%Q.
Proof.
 intros Hn Ha Hupdate. eapply cfg_completed_update_timing_contains;
 [apply cfg_demo_entry_contains; exact Hn|exact Ha|exact Hupdate].
Qed.
