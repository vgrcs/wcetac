(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith Relation_Operators.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 AssemblyOrderValues AssemblyOrderTests MachineRoundCore CfgRound CfgFreshness CfgLocalTiming
 CfgRoundCapacity CfgProgressAccountingTests.
Import ListNotations.
Example cfg_seventeen_retirements_round_capacity : cfg_total_round_capacity 5 2=89%nat.
Proof. reflexivity. Qed.
(* Quantified over every actual running trace, not just a bounded test run. *)
Theorem cfg_up_round_capacity parameters model file entry zero signed unsigned delay
 before clock labels events after finish :
 order_gamma (order_test_initial 0 0) (fst before) ->
 clos_refl_trans _ (cfg_successful_step order_up_program parameters)
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) before ->
 cfg_running_trace order_up_program parameters delay before clock labels events after finish ->
 (length labels<=89)%nat.
Proof.
 intros Hinitial Hrun Htrace.
 exact (cfg_checked_round_capacity order_up_program parameters model file entry zero signed unsigned delay
 12 (order_test_initial 0 0) order_up_rows [0%Z] [(R0,(-1)%Z)] order_up_offsets 5 cfg_up_progress_ranks 2
 before clock labels events after finish cfg_up_count_and_progress_accepted Hinitial Hrun Htrace).
Qed.
From WcetProof Require Import CfgObservationAccounting CfgCountdownTests MachineRoundCoreTests.
Fixpoint cfg_test_retirement_rounds fuel state core :=
 match fuel with
 | O=>Some []
 | S rest=>match cfg_prepare countdown_program round_test_model state core with
   | RoundCoreUnknown _=>None
   | RoundCoreSuccess (next,prepared)=>
     option_map (cons (cfg_retirement_count (machine_round_prepared_events prepared)))
       (cfg_test_retirement_rounds rest next (machine_round_prepared_after prepared)) end end.
Example cfg_initial_fill_needs_four_nonretiring_rounds :
 cfg_test_retirement_rounds 5 countdown_state countdown_core=Some [0%nat;0%nat;0%nat;0%nat;1%nat].
Proof. vm_compute; reflexivity. Qed.
