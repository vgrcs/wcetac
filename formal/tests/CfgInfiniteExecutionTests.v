(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith QArith.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 AssemblyOrderValues AssemblyOrderTests MachineRoundCore MachineRoundCoreTests ComparisonRound
 CfgRound CfgLocalTiming CfgServiceRealization CfgFetchAddresses LocalRoundTiming
 CfgCountdownTests CfgProgressIntegrationTests CfgProgressAccountingTests
 CfgEmptyProgress CfgInfiniteExecution.
Import ListNotations.
Open Scope Z_scope.

Example cfg_up_supported_source : cfg_supported_source_image order_up_program.
Proof.
 intros address instruction; unfold order_up_program.
 destruct (address =? 0) eqn:H0.
 - apply Z.eqb_eq in H0; subst address; intro H; inversion H; subst instruction.
   split; [reflexivity|eexists; reflexivity].
 - destruct (address =? 4) eqn:H4.
   + apply Z.eqb_eq in H4; subst address; intro H; inversion H; subst instruction.
     split; [reflexivity|eexists; reflexivity].
   + destruct (address =? 8) eqn:H8; [|discriminate].
     apply Z.eqb_eq in H8; subst address; intro H; inversion H; subst instruction.
     split; [reflexivity|eexists; reflexivity].
Qed.
Example cfg_empty_old_done_slot_refills :
 match cfg_prepare countdown_program round_test_model countdown_state
 (round_test_core countdown_file (MachineRoundSlots (RoundReusable RoundReady)
 (RoundReusable RoundOldDone) (RoundReusable RoundReady)) 7 0) with
 | RoundCoreSuccess (_,prepared)=>~CfgExitCorrespondence.cfg_drained (machine_round_prepared_after prepared)
 | _=>False end.
Proof. vm_compute; discriminate. Qed.

Theorem cfg_up_no_infinite_nonterminal_pipeline delay states clocks labels events departure :
 (forall n,cfg_completed_update order_up_program round_test_model delay
 (states n) (clocks n) (labels n) (events n) (states (S n)) (clocks (S n))) ->
 states 0%nat=(OrderState (LoopState 0 round_test_zero false) false false,
 machine_round_initial round_test_model round_test_zero 0) ->
 local_pending_service (cfg_emitted_pending order_up_program round_test_model delay (states 0%nat) (clocks 0%nat)) departure delay ->
 order_gamma (order_test_initial 0 0) (fst (states 0%nat)) ->
 (forall n,order_up_program (order_pc (fst (states n)))<>None) -> False.
Proof.
 intros Hupdates Hinitial Hservice Hvalue Hnonterminal.
 eapply (cfg_no_infinite_nonterminal_run order_up_program round_test_model delay states clocks labels events Hupdates
 round_test_model round_test_zero 0 false false false departure 12 (order_test_initial 0 0)
 order_up_rows [0] [(R0,-1)] order_up_offsets 5 cfg_up_progress_ranks 2);
 [exact Hinitial|exact cfg_up_supported_source|exact Hservice|exact cfg_up_count_and_progress_accepted|exact Hvalue|exact Hnonterminal].
Qed.
