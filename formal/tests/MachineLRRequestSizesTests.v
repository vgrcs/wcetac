(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List QArith.
From WcetProof Require Import MachineRoundCore CfgRound MemoryPipelineRound
 LRPendingEvents LRSemantics MachineServiceEvents MachineLRExecution MachineLRRequestSizes.
Import ListNotations.
Local Open Scope Q_scope.
Example cfg_wrong_size_cannot_be_emitted program parameters state core next prepared clock request :
 cfg_prepare program parameters state core=RoundCoreSuccess(next,prepared) ->
 machine_service_request clock prepared=Some request ->
 lr_pending_size request <> round_core_model_request_size parameters -> False.
Proof.
 intros Hp Hr Hwrong. apply Hwrong.
 eapply prepared_service_request_size; [|exact Hp|exact Hr].
 intros; eapply cfg_prepare_request_size; eauto.
Qed.
Example memory_history_wrong_size_rejected program parameters theta rho state core service
 requests events final last finish request :
 memory_lr_trace program parameters theta rho state core service requests events final last finish ->
 In request requests ->
 lr_pending_size request <> round_core_model_request_size parameters -> False.
Proof.
 intros Htrace Hin Hwrong. apply Hwrong.
 pose proof (memory_lr_request_sizes _ _ _ _ _ _ _ _ _ _ _ _ Htrace) as Hsizes.
 rewrite Forall_forall in Hsizes. apply Hsizes; exact Hin.
Qed.
