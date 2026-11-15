(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Arith QArith Lqa.
From WcetProof Require Import RoundRobinResource RoundRobinFIFO.
Import ListNotations.
Local Open Scope nat_scope.
Definition queued_requests := [(0,1);(0,1);(10,1)].
Example queued_and_idle_departures :
  rr_fifo queued_requests (fun _ _ => true) 0 1 [0;1] = Some ([2;4;11],[0;1]).
Proof. vm_compute; reflexivity. Qed.
Example unit_completion_needs_no_repeated_latency :
  rr_serve 2 (fun _ _ => true) 0 1 [0;1] 1 = Some (2,[0;1]).
Proof. vm_compute; reflexivity. Qed.
Example idle_arbitration_changes_priority :
  rr_idle 6 (fun _ _ => true) 4 1 [0;1] = [1;0].
Proof. vm_compute; reflexivity. Qed.
Example queued_lr_envelopes :
  Forall2 Qeq (rr_envelopes 2 0 queued_requests) [3%Q;5%Q;13%Q].
Proof. vm_compute; repeat constructor. Qed.
Example bound_all_departures_with_arbitrary_competitors others :
  exists finishes final,
    rr_fifo queued_requests others 0 1 [0;1] = Some (finishes,final) /\
    Forall2 (fun actual bound => (rr_qnat actual <= bound)%Q)
      finishes (rr_envelopes 2 0 queued_requests).
Proof.
  destruct (rr_fifo_completion queued_requests others 0 1 [0;1] 0
    ltac:(repeat constructor; simpl; intuition discriminate) ltac:(simpl; auto)
    ltac:(vm_compute; easy)) as [finishes [final [Hrun [Hbounds Hperm]]]].
  exists finishes,final; auto.
Qed.
Example later_arrivals_do_not_revise_departures :
  exists earlier boundary,
    rr_fifo [(0,1);(0,1)] (fun _ _ => true) 0 1 [0;1] = Some (earlier,boundary) /\
    firstn 2 [2;4;11] = earlier.
Proof.
  exact (rr_fifo_prefix_stable [(0,1);(0,1)] [(10,1)] (fun _ _ => true)
    0 1 [0;1] [2;4;11] [0;1] queued_and_idle_departures).
Qed.
Definition rr_paced_requests (k : nat) := (k,1).
Example infinite_stream_third_departure others :
  exists finish,
    rr_fifo_stream_departure rr_paced_requests others 0 1 [0;1] 2 finish /\
    (rr_qnat finish <= 7)%Q.
Proof.
  set (b := nth 2 (rr_envelopes 2 0 (map rr_paced_requests (seq 0 3))) 0%Q).
  destruct (rr_fifo_stream_completion rr_paced_requests others 0 1 [0;1] 0 2 b
    ltac:(repeat constructor; simpl; intuition discriminate) ltac:(simpl; auto)
    ltac:(vm_compute; easy) ltac:(reflexivity)) as [finish [Hf Hb]].
  exists finish; split; [exact Hf|].
  assert (E : (b == 7)%Q) by (vm_compute; reflexivity).
  rewrite E in Hb. exact Hb.
Qed.
Print Assumptions bound_all_departures_with_arbitrary_competitors.
Print Assumptions infinite_stream_third_departure.
