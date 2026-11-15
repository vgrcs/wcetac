(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Lqa Lists.List.
From WcetProof Require Import LRService LRHistory LRBusyMaximality LRPartitionSeparation
  LRIntervalDemand LRPartitionSeparationTests.
Import ListNotations.
Local Open Scope Q_scope.

Lemma interval_order_nil : lr_history_arrival_ordered [].
Proof. intros before r after E. destruct before; discriminate. Qed.
Lemma interval_order_cons first rest :
  (forall r, In r rest -> lr_request_arrival first <= lr_request_arrival r) ->
  lr_history_arrival_ordered rest -> lr_history_arrival_ordered (first :: rest).
Proof.
  intros Hfirst Hrest before r after E later Hin.
  destruct before as [|head before].
  - simpl in E. inversion E; subst. apply Hfirst; exact Hin.
  - simpl in E. inversion E; subst. eapply Hrest; eauto.
Qed.
Lemma separation_arrival_ordered : lr_history_arrival_ordered separation_requests.
Proof.
  unfold separation_requests.
  apply interval_order_cons.
  - intros r [<-|[<-|[<-|[]]]]; vm_compute; easy.
  - apply interval_order_cons.
    + intros r [<-|[<-|[]]]; vm_compute; easy.
    + apply interval_order_cons.
      * intros r [<-|[]]; vm_compute; easy.
      * apply interval_order_cons.
        -- intros r Hin; contradiction.
        -- exact interval_order_nil.
Qed.

Example full_trace_selects_exact_middle_group :
  lr_requests_between 4 5 separation_requests = lr_period_requests separation_second.
Proof.
  exact (computed_partition_exact_interval_owner 1 separation_requests
    [separation_first] separation_second [separation_third] ltac:(lra)
    separation_positive separation_arrival_ordered separation_partition_exact).
Qed.
Example full_trace_middle_busy_interval_right_maximal :
  lr_right_maximal 1 4 5 (lr_interval_demand separation_requests 4).
Proof.
  exact (computed_partition_full_trace_right_maximal 1 separation_requests
    [separation_first] separation_second [separation_third] ltac:(lra)
    separation_positive separation_arrival_ordered separation_partition_exact).
Qed.
Example earlier_work_not_credited_to_middle_owner :
  lr_interval_demand separation_requests 4 5 == 1 /\
  lr_history_arrived separation_requests 5 == 3.
Proof. vm_compute; split; reflexivity. Qed.
Example exact_lower_arrival_included :
  lr_requests_between 4 4 separation_requests = [LRHistoryRequest 4 1 99].
Proof. vm_compute; reflexivity. Qed.
Example no_arrival_in_open_gap :
  lr_requests_between (5#2) (7#2) separation_requests = [].
Proof. vm_compute; reflexivity. Qed.
Print Assumptions full_trace_selects_exact_middle_group.
Print Assumptions full_trace_middle_busy_interval_right_maximal.
