(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List Bool Arith ZArith QArith.
From WcetProof Require Import Invariant InvariantCoveragePositions LocalRoundTiming
 CfgLocalClosure CfgLocalTiming CfgTimingPaths CfgCollectingTests CfgCheckedInvariantTests.
Import ListNotations.
Definition cfg_position_evidence : invariant_evidence nat :=
 {| annotation_count:=2; entry_reference:=0;
 annotation_at:=fun _=>Some 0%nat; coverage_at:=fun _=>Some [Some 0%nat;Some 1%nat] |}.
Example cfg_equal_successors_can_have_distinct_labels :
 check_coverage Nat.eqb cfg_position_evidence
 (map (fun x=>Some (fst x)) [(0%nat,LocalCacheHit);(0%nat,LocalCacheMiss)])
 [Some 0%nat;Some 1%nat]=true.
Proof. reflexivity. Qed.
Example cfg_label_reference_pairing_is_not_swappable :
 ~In ((0%nat,LocalCacheMiss),Some 0%nat)
 (combine [(0%nat,LocalCacheHit);(0%nat,LocalCacheMiss)] [Some 0%nat;Some 1%nat]).
Proof. simpl; intros [H|[H|H]]; discriminate || contradiction. Qed.
Theorem cfg_countdown_checked_path_and_charge evidence n delay clock labels events after finish :
 cfg_local_check cfg_demo evidence=true -> (1<=n<=3)%Z ->
 cfg_running_trace (cfg_local_program cfg_demo) (cfg_local_model cfg_demo) delay
 (cfg_entry_state n,cfg_entry_core n) clock labels events after finish ->
 exists target, cfg_timing_path cfg_demo evidence (entry_reference evidence) labels target /\
 (finish-clock<=local_round_charge_sum delay labels)%Q.
Proof.
 intros Hcheck Hn Htrace. eapply cfg_checked_initial_timing_charge;
 [exact Hcheck|apply cfg_demo_entry_contains; exact Hn|exact Htrace].
Qed.
