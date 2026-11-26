(* SPDX-License-Identifier: BSD-3-Clause
   Operational witnesses: continued rotation, real idle arbitration, and
   multiple requests. No supplied finish/envelope is an acceptance premise. *)
From Stdlib Require Import List Arith.
From WcetProof Require Import RoundRobinFIFO RoundRobinMachineService.
Import ListNotations.
Example rr_two_clients_first_request :
 rr_fifo [(0,1)] (fun _ _=>true) 0 0 [1;0]=Some([2],[1;0]).
Proof. reflexivity. Qed.
Example rr_idle_rotation_is_preserved :
 rr_fifo [(5,1)] (fun _ _=>true) 2 0 [1;0]=Some([6],[1;0]).
Proof. reflexivity. Qed.
Example rr_continuing_request_history :
 rr_fifo [(0,1);(5,1)] (fun _ _=>true) 0 0 [1;0]=Some([2;6],[1;0]).
Proof. reflexivity. Qed.
Example rr_machine_fetch_at_actual_arrival :
 rr_machine_service 1 (fun _ _=>true) 0 true
 (RRMachineClock 5 2 [1;0]) (RRMachineClock 6 6 [1;0]).
Proof. change 6 with (Nat.max (S 5) 6) at 1. constructor; reflexivity. Qed.
Example rr_machine_idle_does_not_reset_resource :
 rr_machine_service 1 (fun _ _=>true) 0 false
 (RRMachineClock 2 2 [1;0]) (RRMachineClock 3 2 [1;0]).
Proof. constructor. Qed.
