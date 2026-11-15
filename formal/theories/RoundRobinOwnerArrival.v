(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Derive owner arrival obligations from the existing virtual busy-period
   construction. The rational theorem permits arbitrary positive sizes;
   the executable unit adapter preserves natural arrival boundaries. *)
From Stdlib Require Import List Arith ZArith Lia QArith Lqa.
From WcetProof Require Import LRService LRHistory RoundRobinResource RoundRobinOwnerService.
Import ListNotations.
Local Open Scope Q_scope.

Fixpoint rr_history_owner_arrivals rho base requests : Prop :=
  match requests with
  | [] => True
  | r::rest => lr_request_arrival r <= base /\
      rr_history_owner_arrivals rho (base + lr_request_size r/rho) rest
  end.
Lemma rr_history_arrivals_base rho x y requests :
  x == y -> rr_history_owner_arrivals rho x requests -> rr_history_owner_arrivals rho y requests.
Proof.
  revert x y. induction requests as [|r rest IH]; intros x y E H; [exact I|].
  destruct H as [Ha Hr]. split; [lra|]. apply (IH (x+lr_request_size r/rho) (y+lr_request_size r/rho)); [lra|exact Hr].
Qed.
Lemma rr_history_arrivals_app rho base before after :
  rr_history_owner_arrivals rho base before ->
  rr_history_owner_arrivals rho (base + lr_history_work before/rho) after ->
  rr_history_owner_arrivals rho base (before ++ after).
Proof.
  revert base. induction before as [|r rest IH]; intros base Hb Ha; simpl in *.
  - eapply rr_history_arrivals_base; [|exact Ha]. unfold Qdiv; ring.
  - destruct Hb as [Hr Hrest]. split; [exact Hr|]. apply IH; [exact Hrest|].
    eapply rr_history_arrivals_base; [|exact Ha]. unfold Qdiv; ring.
Qed.

Theorem virtual_period_owner_arrivals rho p :
  lr_virtual_busy_period rho p ->
  rr_history_owner_arrivals rho (lr_period_base p) (lr_period_requests p).
Proof.
  intros Hv. induction Hv as [r|p r Hv IH Hcontinue].
  - simpl; split; [apply Qle_refl|exact I].
  - unfold lr_period_add; simpl. apply rr_history_arrivals_app; [exact IH|].
    split; [|exact I]. unfold lr_period_continues in Hcontinue.
    apply Qle_bool_iff in Hcontinue. exact Hcontinue.
Qed.

Definition rr_unit_history_request arrival := LRHistoryRequest (rr_qnat arrival) 1 0.
Lemma rr_unit_history_arrival_bridge population base arrivals :
  (0 < population)%nat ->
  rr_history_owner_arrivals (1/rr_qnat population) (rr_qnat base)
    (map rr_unit_history_request arrivals) ->
  rr_owner_arrivals population base arrivals.
Proof.
  intros Hpop. revert base. induction arrivals as [|a rest IH]; intros base H;
    [exact I|]. destruct H as [Ha Hr]. split.
  - change (rr_qnat a <= rr_qnat base) in Ha. unfold rr_qnat in Ha.
    rewrite <- Zle_Qle in Ha. apply Nat2Z.inj_le; exact Ha.
  - apply IH. eapply rr_history_arrivals_base; [|exact Hr].
    change (rr_qnat base + 1/(1/rr_qnat population) == rr_qnat (base+population)).
    rewrite rr_qnat_add.
    assert (HN : 0 < rr_qnat population).
    { change (rr_qnat 0 < rr_qnat population). unfold rr_qnat.
      rewrite <- Zlt_Qlt. apply Nat2Z.inj_lt; exact Hpop. }
    field; lra.
Qed.

Theorem computed_unit_owner_arrivals population base arrivals :
  (0 < population)%nat ->
  lr_virtual_busy_period (1/rr_qnat population)
    (LRHistoryPeriod (rr_qnat base) (map rr_unit_history_request arrivals)) ->
  rr_owner_arrivals population base arrivals.
Proof.
  intros Hpop Hv. apply rr_unit_history_arrival_bridge; [exact Hpop|].
  exact (virtual_period_owner_arrivals _ _ Hv).
Qed.
Print Assumptions virtual_period_owner_arrivals.
Print Assumptions computed_unit_owner_arrivals.
