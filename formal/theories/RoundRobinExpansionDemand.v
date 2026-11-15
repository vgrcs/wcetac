(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Unit expansion preserves LR demand and exact interval ownership. *)
From Stdlib Require Import List Arith Lia QArith Lqa.
From WcetProof Require Import LRHistory LRIntervalDemand LRLeftMaximality
  LRCycleBusy LRCycleConverse RoundRobinResource RoundRobinHistoryUnits.
Import ListNotations.
Local Open Scope Q_scope.

Definition rr_request_history (request : nat*nat) :=
  LRHistoryRequest (rr_qnat (fst request)) (rr_qnat (snd request)) 0.
Definition rr_natural_history requests := map rr_request_history requests.
Definition rr_select_requests base endpoint requests :=
  filter (fun request : nat*nat =>
    Qle_bool base (rr_qnat (fst request)) && Qle_bool (rr_qnat (fst request)) endpoint) requests.

Lemma rr_repeat_interval_demand arrival size base time :
  lr_interval_demand (rr_natural_history (repeat (arrival,1%nat) size)) base time ==
    if Qle_bool base (rr_qnat arrival) && Qle_bool (rr_qnat arrival) time
    then rr_qnat size else 0.
Proof.
  induction size as [|size IH].
  - change (0 == if Qle_bool base (rr_qnat arrival) && Qle_bool (rr_qnat arrival) time then 0 else 0).
    destruct (_ && _)%bool; reflexivity.
  - change (lr_interval_demand (rr_request_history (arrival,1%nat) ::
      rr_natural_history (repeat (arrival,1%nat) size)) base time ==
      if Qle_bool base (rr_qnat arrival) && Qle_bool (rr_qnat arrival) time then rr_qnat (S size) else 0).
    rewrite cycle_demand_cons, IH.
    cbn [rr_request_history lr_request_arrival lr_request_size fst snd].
    destruct (_ && _)%bool; [|ring].
    change (rr_qnat 1 + rr_qnat size == rr_qnat (1+size)).
    rewrite rr_qnat_add; reflexivity.
Qed.

Theorem rr_expansion_interval_demand requests base time :
  lr_interval_demand (rr_natural_history (rr_expand_requests requests)) base time ==
    lr_interval_demand (rr_natural_history requests) base time.
Proof.
  induction requests as [|[arrival size] rest IH]; [reflexivity|].
  change (lr_interval_demand (rr_natural_history
    (repeat (arrival,1%nat) size ++ rr_expand_requests rest)) base time ==
    lr_interval_demand (rr_request_history (arrival,size)::rr_natural_history rest) base time).
  unfold rr_natural_history at 1. rewrite map_app, interval_demand_app.
  fold (rr_natural_history (repeat (arrival,1%nat) size)).
  fold (rr_natural_history (rr_expand_requests rest)).
  rewrite rr_repeat_interval_demand, IH, cycle_demand_cons. reflexivity.
Qed.

Theorem rr_expansion_cycle_busy rho requests lo hi :
  lr_cycle_busy rho (rr_natural_history (rr_expand_requests requests)) lo hi <->
  lr_cycle_busy rho (rr_natural_history requests) lo hi.
Proof.
  split; intros [Hrange Hbusy]; split; [exact Hrange| |exact Hrange|];
    intros tick Htick; specialize (Hbusy tick Htick).
  - rewrite rr_expansion_interval_demand in Hbusy; exact Hbusy.
  - rewrite rr_expansion_interval_demand; exact Hbusy.
Qed.

Theorem rr_expansion_cycle_maximal rho requests lo hi :
  lr_cycle_maximal rho (rr_natural_history (rr_expand_requests requests)) lo hi <->
  lr_cycle_maximal rho (rr_natural_history requests) lo hi.
Proof.
  split; intros [Hbusy Hmax]; split.
  - apply rr_expansion_cycle_busy; exact Hbusy.
  - intros earlier later He Hl Hb. apply Hmax; try assumption.
    apply rr_expansion_cycle_busy; exact Hb.
  - apply rr_expansion_cycle_busy; exact Hbusy.
  - intros earlier later He Hl Hb. apply Hmax; try assumption.
    apply rr_expansion_cycle_busy; exact Hb.
Qed.

Lemma rr_selected_history base endpoint requests :
  rr_natural_history (rr_select_requests base endpoint requests) =
    lr_requests_between base endpoint (rr_natural_history requests).
Proof.
  induction requests as [|[arrival size] rest IH]; [reflexivity|].
  unfold rr_select_requests, rr_natural_history, lr_requests_between, lr_requests_from in *.
  cbn [filter map rr_request_history fst snd lr_request_arrival].
  destruct (Qle_bool base (rr_qnat arrival)) eqn:E1;
    destruct (Qle_bool (rr_qnat arrival) endpoint) eqn:E2; simpl;
    rewrite IH; try rewrite E2; reflexivity.
Qed.

Lemma rr_select_repeat base endpoint arrival size :
  rr_select_requests base endpoint (repeat (arrival,1%nat) size) =
    if Qle_bool base (rr_qnat arrival) && Qle_bool (rr_qnat arrival) endpoint
    then repeat (arrival,1%nat) size else [].
Proof.
  induction size; [destruct (_ && _)%bool; reflexivity|].
  change ((if Qle_bool base (rr_qnat arrival) && Qle_bool (rr_qnat arrival) endpoint
    then (arrival,1%nat)::rr_select_requests base endpoint (repeat (arrival,1%nat) size)
    else rr_select_requests base endpoint (repeat (arrival,1%nat) size)) =
    if Qle_bool base (rr_qnat arrival) && Qle_bool (rr_qnat arrival) endpoint
    then repeat (arrival,1%nat) (S size) else []).
  rewrite IHsize. destruct (_ && _)%bool; reflexivity.
Qed.

Theorem rr_expansion_select requests base endpoint :
  rr_select_requests base endpoint (rr_expand_requests requests) =
    rr_expand_requests (rr_select_requests base endpoint requests).
Proof.
  induction requests as [|[arrival size] rest IH]; [reflexivity|].
  change (rr_select_requests base endpoint
    (repeat (arrival,1%nat) size ++ rr_expand_requests rest) =
    rr_expand_requests (rr_select_requests base endpoint ((arrival,size)::rest))).
  unfold rr_select_requests at 1. rewrite filter_app.
  fold (rr_select_requests base endpoint (repeat (arrival,1%nat) size)).
  fold (rr_select_requests base endpoint (rr_expand_requests rest)).
  rewrite rr_select_repeat, IH.
  unfold rr_select_requests at 2. cbn [filter fst snd].
  destruct (_ && _)%bool; reflexivity.
Qed.

Theorem rr_expansion_exact_owner requests base endpoint :
  lr_requests_between base endpoint (rr_natural_history (rr_expand_requests requests)) =
    rr_natural_history (rr_expand_requests (rr_select_requests base endpoint requests)).
Proof. rewrite <- rr_selected_history, rr_expansion_select; reflexivity. Qed.
Print Assumptions rr_expansion_interval_demand.
Print Assumptions rr_expansion_cycle_maximal.
Print Assumptions rr_expansion_exact_owner.
