(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List Bool ZArith Lia.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineRoundCoreTests
 CfgRound CfgCountdownTests CfgOccurrenceTests CfgFreshness CollectingNormalized.
Import ListNotations.

Theorem normalized_test_run_preserves_freshness fuel state core final final_core :
 cfg_fresh core ->
 cfg_normalized_test_run fuel state core = RoundCoreSuccess (final,final_core) -> cfg_fresh final_core.
Proof.
 revert state core final final_core. induction fuel as [|fuel IH]; intros state core final final_core Hfresh;
 cbn [cfg_normalized_test_run]; destruct (countdown_done state core).
 - intro H; inversion H; subst; exact Hfresh.
 - discriminate.
 - intro H; inversion H; subst; exact Hfresh.
 - destruct (cfg_prepare countdown_program round_test_model state (round_normalize_names core))
     as [[next prepared]|reason] eqn:Hround; try discriminate.
   eapply IH. eapply cfg_prepare_preserves_freshness; [apply cfg_normalize_preserves_freshness; exact Hfresh|exact Hround].
Qed.
Example fresh_fetch_after_empty_core_normalization :
 match cfg_prepare countdown_program round_test_model countdown_state
 (round_normalize_names (round_test_core countdown_file
 (MachineRoundSlots (RoundReusable RoundReady) (RoundReusable RoundReady) (RoundReusable RoundReady)) 31 0)) with
 | RoundCoreSuccess (_,prepared)=>round_core_next_issue (machine_round_prepared_after prepared)
 | _=>99%nat end = 1%nat.
Proof. vm_compute. reflexivity. Qed.
Example stale_fresh_counter_is_not_well_formed :
 ~ cfg_fresh (round_test_core named_branch_file
 (MachineRoundSlots (RoundActive (round_test_task RoundDI 17 8 named_branch_file []))
 (RoundReusable RoundReady) (RoundReusable RoundReady)) 17 12).
Proof. intro H. inversion H; subst. vm_compute in H2. lia. Qed.
