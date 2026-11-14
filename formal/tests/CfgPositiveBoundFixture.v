(* SPDX-License-Identifier: BSD-3-Clause
   Nonempty source with backward edges, using separately established count
   evidence. The OCaml test proposes pipeline/graph/LP evidence independently. *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValues AssemblyOrderValues
 AssemblyOrderTests CfgProgressAccountingTests MachineRoundCore CollectingSlots
 CollectingReification CfgCollectingTests CfgLocalClosure CfgBoundComposition.
Import ListNotations.
Definition cfg_up_registers := fun _:nat=>SignedInterval 0 0.
Definition cfg_up_value := OrderValue (ValueState 0 cfg_up_registers false) (Some false) (Some false).
Definition cfg_up_core := CollectingCore cfg_up_registers 0
 (CollectingSlots (CollectingReusable RoundReady) (CollectingReusable RoundReady)
 (CollectingReusable RoundReady)) 0 0 (fun _=>None).
Definition cfg_up_problem := CfgLocalProblem order_up_program cfg_demo_model [0%Z;4%Z;8%Z] 12
 (cfg_up_value,collecting_reify [0%Z;4%Z;8%Z] cfg_up_core).
Definition cfg_up_bound_check evidence delay graph witness project dimensions_at :=
 cfg_bound_components_check cfg_up_problem evidence delay graph witness project dimensions_at
 (order_test_initial 0 0) order_up_rows [0%Z] [(R0,(-1)%Z)] order_up_offsets 5 cfg_up_progress_ranks 2.
From Stdlib Require Import Lia QArith.
From WcetProof Require Import MachineInstructions AssemblyValueSemantics AssemblyOrderSemantics CollectingFinite CollectingNormalized
 CfgCheckedInvariant CfgFreshness CfgLocalTiming CfgServiceRealization CfgMaximalExecution
 CfgInfiniteExecutionTests LocalRoundTiming Flow.
Definition cfg_up_file := fun _:nat=>0%Z.
Definition cfg_up_beginning :=
 (OrderState (LoopState 0 cfg_up_file false) false false,machine_round_initial cfg_demo_model cfg_up_file 0).
Lemma cfg_up_pipeline_initial_contains :
 cfg_normalized_gamma (cfg_local_entry cfg_up_problem) cfg_up_beginning.
Proof.
 assert (Hr:machine_registers_gamma cfg_up_registers cfg_up_file).
 { intro key; unfold cfg_up_registers,cfg_up_file,interval_gamma,word_minimum,word_maximum; simpl; lia. }
 split.
 - split.
   + unfold order_gamma,value_gamma,cfg_up_problem,cfg_up_value,cfg_up_beginning; simpl.
     split; [split; [reflexivity|split; [reflexivity|intros; apply Hr]]|split; reflexivity].
   + split.
     * change (collecting_core_gamma
       (collecting_finite_core_meaning (collecting_reify [0%Z;4%Z;8%Z] cfg_up_core))
       (machine_round_initial cfg_demo_model cfg_up_file 0)).
       apply collecting_reify_contains,collecting_initial_cold_contains; exact Hr.
     * intros key Hkey; reflexivity.
 - apply cfg_initial_freshness.
Qed.
Lemma cfg_up_count_initial_contains : order_gamma (order_test_initial 0 0) (fst cfg_up_beginning).
Proof.
 unfold order_gamma,value_gamma,order_test_initial,cfg_up_beginning; simpl.
 split; [split; [reflexivity|split; [reflexivity|]]|split; exact I].
 intros key Hkey; unfold register_write,cfg_up_file; simpl.
 replace (register_key R0) with 0%nat by reflexivity.
 destruct (Nat.eqb key 0); unfold value_top,interval_gamma,word_minimum,word_maximum; simpl; lia.
Qed.
Theorem cfg_up_checked_maximal_bound evidence delay graph witness project dimensions_at start departure
 labels events after finish :
 cfg_up_bound_check evidence delay graph witness project dimensions_at=true ->
 local_pending_service (cfg_emitted_pending order_up_program cfg_demo_model delay cfg_up_beginning start) departure delay ->
 cfg_running_trace order_up_program cfg_demo_model delay cfg_up_beginning start labels events after finish ->
 cfg_finite_maximal order_up_program cfg_demo_model delay after finish ->
 (finish-start<=flow_claimed witness)%Q.
Proof.
 intros Hcheck Hservice Htrace Hmaximal.
 pose proof (cfg_checked_finite_maximal_bound cfg_up_problem evidence delay graph witness project dimensions_at
 cfg_up_file 0 false false false start departure (order_test_initial 0 0) order_up_rows [0%Z]
 [(R0,(-1)%Z)] order_up_offsets 5 cfg_up_progress_ranks 2 labels events after finish
 Hcheck cfg_up_supported_source Hservice cfg_up_count_initial_contains cfg_up_pipeline_initial_contains Htrace Hmaximal) as [_ Hbound].
 exact Hbound.
Qed.
