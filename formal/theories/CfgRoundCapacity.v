(* SPDX-License-Identifier: BSD-3-Clause
   Independent count/progress evidence supplies an upper bound on completed
   pipeline rounds through a separately proved scheduling-progress theorem. *)
From Stdlib Require Import List ZArith Lia Relation_Operators.
From WcetProof Require Import AssemblyValueSemantics AssemblyOrderSemantics AssemblyOrderValues
 AssemblyOrderTermination MachineRoundCore CfgRound CfgFreshness CfgLocalTiming
 CfgObservationAccounting CfgRoundCounting CfgProgressAccounting.
Definition cfg_total_round_capacity upper cap := (5*Z.to_nat ((cap+1)*upper+cap)+4)%nat.
Theorem cfg_checked_round_capacity program parameters model file entry zero signed unsigned delay
 exit initial rows sites terms offsets upper ranks cap before clock labels events after finish :
 order_total_check program exit initial rows sites terms offsets upper ranks cap=true ->
 order_gamma initial (fst before) ->
 clos_refl_trans _ (cfg_successful_step program parameters)
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) before ->
 cfg_running_trace program parameters delay before clock labels events after finish ->
 (length labels<=cfg_total_round_capacity upper cap)%nat.
Proof.
 intros Hcheck Hinitial Hrun Htrace.
 pose proof (cfg_round_count_from_retirements program parameters model file entry zero signed unsigned delay
 (length labels) before clock labels events after finish Hrun Htrace (Nat.le_refl _)) as Hrounds.
 pose proof (cfg_checked_progress_bounds_retirement_observations program parameters delay exit initial rows sites terms offsets upper ranks cap
 before clock labels events after finish Hcheck Hinitial
 (cfg_running_trace_completed _ _ _ _ _ _ _ _ _ Htrace)) as Hcounts.
 unfold cfg_total_round_capacity; lia.
Qed.
