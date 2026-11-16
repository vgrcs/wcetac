(* SPDX-License-Identifier: BSD-3-Clause
   The actual executable preparation trace determines the arrival-only service
   history. No schedule or producer-origin premise is used. Arbitrary entry
   histories are permitted when represented by the incoming service block. *)
From Stdlib Require Import List QArith Lqa.
From WcetProof Require Import MachineRoundCore LRPendingEvents LRSemantics LRRoundHistory
 MachineServiceEvents MachineLRExecution.
Import ListNotations.
Local Open Scope Q_scope.
Lemma machine_lr_step_history theta rho history service prepared after :
 0 <= theta -> lr_round_history_matches theta rho history service ->
 lr_service_step theta rho (machine_service_event prepared) service after ->
 lr_round_history_matches theta rho (history++emitted_requests (lr_service_clock service) prepared) after.
Proof.
 intros Htheta Hhistory Hstep.
 unfold machine_service_event in Hstep; unfold emitted_requests,machine_service_request.
 destruct (machine_round_prepared_request prepared) as [request|] eqn:Hrequest.
 - inversion Hstep; subst.
   apply (lr_round_history_after theta rho history service
    (LRPendingRequest (lr_pending_id request) (lr_pending_owner request) (lr_service_clock service) (lr_pending_size request))
    (LRDepartureEvent (lr_pending_id request) finish) Htheta Hhistory eq_refl).
 - rewrite app_nil_r. inversion Hstep; subst. apply lr_round_history_idle; exact Hhistory.
Qed.
Section Prefix.
Context {Architecture:Type}.
Variable prepare : Architecture -> machine_round_core -> machine_round_result (Architecture*machine_round_prepared).
Theorem machine_lr_prefix_history theta rho state core service requests events final last finish :
 0 <= theta ->
 machine_lr_trace prepare theta rho state core service requests events final last finish ->
 forall history,lr_round_history_matches theta rho history service ->
 lr_round_history_matches theta rho (history++requests) finish.
Proof.
 intros Htheta Htrace; induction Htrace; intros history Hhistory.
 - now rewrite app_nil_r.
 - rewrite app_assoc. apply IHHtrace.
   eapply machine_lr_step_history; eauto.
Qed.
Theorem machine_lr_initial_history theta rho state core requests events final last finish :
 0 <= theta ->
 machine_lr_trace prepare theta rho state core (lr_service_initial theta) requests events final last finish ->
 lr_round_history_matches theta rho requests finish.
Proof.
 intros Htheta Htrace.
 exact (machine_lr_prefix_history _ _ _ _ _ _ _ _ _ _ Htheta Htrace [] (lr_round_history_initial theta rho)).
Qed.
End Prefix.
Print Assumptions machine_lr_step_history.
Print Assumptions machine_lr_prefix_history.
Print Assumptions machine_lr_initial_history.

From WcetProof Require Import LRService LRPendingOwnership LRPendingStreams LRStreamRecurrence LRUnitService.
Theorem machine_history_selected_work theta rho history service request :
 0 <= theta -> lr_round_history_matches theta rho history service ->
 lr_pending_arrival request=lr_service_clock service ->
 exists earlier,
 lr_busy_work (lr_busy_extend rho (lr_service_block service) (lr_service_clock service) (lr_pending_size request)) ==
 lr_event_work (earlier++[request]).
Proof.
 intros Htheta [Hclock Hblock] Harrival.
 pose proof (lr_round_busy_extend_equiv rho _ _ (lr_service_clock service) (lr_pending_size request) Hblock) as Hextend.
 pose proof (lr_pending_extended_block theta rho (lr_stream_selected_state rho history) request
 Htheta ltac:(rewrite Harrival; exact Hclock)) as Hcomputed.
 rewrite Harrival in Hcomputed.
 destruct (lr_pending_step_current rho (lr_stream_selected_state rho history) request)
 as [period [earlier [Hcurrent [Hrequests Hin]]]].
 exists earlier.
 unfold lr_pending_step_block in Hcomputed; rewrite Hcurrent in Hcomputed.
 destruct Hextend as [_ Hwork]; destruct Hcomputed as [_ Hselected].
 change (lr_busy_work (lr_busy_extend rho (lr_pending_active_block theta (lr_stream_selected_state rho history))
 (lr_service_clock service) (lr_pending_size request)) == lr_event_work (lr_pending_period_requests period)) in Hselected.
 rewrite Hrequests in Hselected. etransitivity; eassumption.
Qed.
Lemma machine_history_indexed_work requests (size:nat->Q) :
 (forall request,In request requests -> size(lr_pending_id request)=lr_pending_size request) ->
 unit_work size (map lr_pending_id requests)=lr_event_work requests.
Proof.
 induction requests as [|request rest IH]; intros Hsizes; simpl; [reflexivity|].
 rewrite (Hsizes request (or_introl eq_refl)),IH; [reflexivity|].
 intros r Hr; apply Hsizes; right; exact Hr.
Qed.
Theorem machine_emitted_history_work theta rho history service prepared request :
 0 <= theta -> lr_round_history_matches theta rho history service ->
 machine_service_request (lr_service_clock service) prepared=Some request ->
 exists earlier,
 lr_busy_work (lr_busy_extend rho (lr_service_block service) (lr_service_clock service) (lr_pending_size request)) ==
 lr_event_work (earlier++[request]).
Proof.
 intros Htheta Hhistory Hrequest. eapply machine_history_selected_work; [exact Htheta|exact Hhistory|].
 unfold machine_service_request in Hrequest.
 destruct (machine_round_prepared_request prepared); [|discriminate].
 inversion Hrequest; reflexivity.
Qed.
Print Assumptions machine_history_selected_work.
Print Assumptions machine_emitted_history_work.

From Stdlib Require Import Sorting.Sorted ZArith.
Section ArrivalOrder.
Context {Architecture:Type}.
Variable prepare : Architecture -> machine_round_core -> machine_round_result (Architecture*machine_round_prepared).
Theorem machine_lr_strict_arrival_order theta rho state core service requests events final last finish :
 machine_lr_trace prepare theta rho state core service requests events final last finish ->
 StronglySorted (fun first second => lr_pending_arrival first < lr_pending_arrival second) requests.
Proof.
 intro Htrace; induction Htrace; [constructor|].
 pose proof (machine_lr_arrival_bounds _ _ _ _ _ _ _ _ _ _ _ Htrace) as Hbounds.
 pose proof (lr_service_step_clock_advances _ _ _ _ _ H0) as Hadvance.
 unfold emitted_requests,machine_service_request.
 destruct (machine_round_prepared_request prepared); simpl; [|exact IHHtrace].
 constructor; [exact IHHtrace|].
 eapply Forall_impl; [|exact Hbounds]. intros request [Harrival Hfinish]; simpl; lra.
Qed.
Theorem machine_lr_elapsed_rounds theta rho state core service requests events final last finish :
 machine_lr_trace prepare theta rho state core service requests events final last finish ->
 inject_Z(Z.of_nat(length events)) <= lr_service_clock finish-lr_service_clock service.
Proof.
 intro Htrace; induction Htrace.
 - change (0 <= lr_service_clock service-lr_service_clock service); lra.
 - cbn [length].
   assert (Hlength: inject_Z(Z.of_nat(S(length events))) == inject_Z(Z.of_nat(length events))+1).
   { rewrite Nat2Z.inj_succ, <-Z.add_1_r, inject_Z_plus; reflexivity. }
   rewrite Hlength. pose proof (lr_service_step_clock_advances _ _ _ _ _ H0); lra.
Qed.
End ArrivalOrder.
Print Assumptions machine_lr_strict_arrival_order.
Print Assumptions machine_lr_elapsed_rounds.
