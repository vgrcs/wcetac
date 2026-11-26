(* SPDX-License-Identifier: BSD-3-Clause
   Embedding a separately PROVED operational completion bound in the existing
   abstract LR service relation. The witness curve is mathematical service,
   not a claim that packet-completion credits satisfy a dense service curve. *)
From Stdlib Require Import QArith Qminmax Lqa.
From WcetProof Require Import LRArithmetic LRService LRSemantics LRIndexedPendingStep.
Local Open Scope Q_scope.
Theorem lr_positive_completion_embeds theta rho before amount finish :
 0<rho -> 0<amount -> lr_service_work_nonnegative before ->
 finish<=lr_finish theta rho (lr_service_clock before) (lr_service_envelope theta rho before) amount ->
 lr_service_step theta rho (LRServiceRequest amount) before
 (indexed_request_after rho before amount finish).
Proof.
 intros Hr Ha Hw Hb.
 set (block:=lr_busy_extend rho (lr_service_block before) (lr_service_clock before) amount).
 assert (Hpositive:0<lr_busy_work block).
 { unfold block,lr_busy_extend,lr_service_work_nonnegative in *.
   destruct (Qlt_le_dec _ _); simpl; lra. }
 assert (Hdeadline:finish<=lr_busy_deadline theta rho block).
 { unfold block; rewrite lr_busy_extend_deadline; exact Hb. }
 unfold indexed_request_after.
 eapply lr_service_request_step with (finish:=finish) (lastFinish:=finish)
 (served:=fun t=>Qmax 0 (rho*(t-lr_busy_base block-theta))); try lra; try assumption.
 - intros t Hstart Hend; apply Qle_refl.
 - intros t Hwork.
   assert (Hcurve:lr_busy_work block<=rho*(t-lr_busy_base block-theta)).
   { change (lr_busy_work block<=Qmax 0 (rho*(t-lr_busy_base block-theta))) in Hwork.
     destruct (Qlt_le_dec (rho*(t-lr_busy_base block-theta)) 0).
     - rewrite Q.max_l in Hwork by lra; lra.
     - rewrite Q.max_r in Hwork by lra; exact Hwork. }
   assert (Heq:rho*(lr_busy_deadline theta rho block-lr_busy_base block-theta)==lr_busy_work block).
   { unfold lr_busy_deadline,lr_busy_end; field; lra. }
   nra.
Qed.
Print Assumptions lr_positive_completion_embeds.
