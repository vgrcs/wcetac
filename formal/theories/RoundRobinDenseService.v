(* SPDX-License-Identifier: BSD-3-Clause
   Explicit dense-time adapter for the existing RR unit-completion credits.
   The resulting latency is (N-1)+1, not N-1. No analyzer default is changed.
   Ownership-to-machine correspondence remains a separate obligation. *)
From Stdlib Require Import List Arith ZArith QArith Lia Lqa.
From WcetProof Require Import LRService LRCompletion LRUnitService LRDiscreteService
 LRDiscreteDense LRHistory LRIntervalDemand LRCycleBusy
 RoundRobinResource RoundRobinFIFO RoundRobinOwnerService RoundRobinUnitAccounting
 RoundRobinExpansionDemand RoundRobinRequestCredits RoundRobinMultiOwnerService RoundRobinFiniteOwnerService.
Import ListNotations.
Local Open Scope Q_scope.
Lemma rr_completed_unit_monotone finish a b :
 a<=b -> rr_completed_unit finish a<=rr_completed_unit finish b.
Proof.
 intro Hab; unfold rr_completed_unit.
 destruct (Qle_bool (rr_qnat finish) a) eqn:Ha;
 destruct (Qle_bool (rr_qnat finish) b) eqn:Hb; try lra.
 apply Qle_bool_iff in Ha.
 assert (Qle_bool (rr_qnat finish) b=true) by (apply Qle_bool_iff; lra).
 congruence.
Qed.
Lemma rr_group_credit_monotone units a b :
 a<=b -> rr_group_credit units a<=rr_group_credit units b.
Proof.
 intro Hab; induction units as [|u rest IH]; [apply Qle_refl|].
 change (rr_completed_unit u a+rr_group_credit rest a<=
 rr_completed_unit u b+rr_group_credit rest b).
 pose proof (rr_completed_unit_monotone u a b Hab); lra.
Qed.
Lemma rr_request_credit_monotone stream others clock target order id a b :
 a<=b -> rr_request_credit stream others clock target order id a<=
 rr_request_credit stream others clock target order id b.
Proof.
 intro Hab; unfold rr_request_credit.
 destruct (rr_request_units stream others clock target order id);
 [apply rr_group_credit_monotone; assumption|apply Qle_refl].
Qed.
Lemma rr_owner_credit_monotone stream others clock target order ids a b :
 a<=b -> unit_service (rr_request_credit stream others clock target order) ids a<=
 unit_service (rr_request_credit stream others clock target order) ids b.
Proof.
 intro Hab; induction ids as [|id ids IH]; simpl; [apply Qle_refl|].
 pose proof (rr_request_credit_monotone stream others clock target order id a b Hab); lra.
Qed.

Theorem rr_dense_owner_pending_service stream n others target order lo hi :
 let owner := filter (fun id=>rr_in_interval lo hi (fst(stream id))) (seq 0 n) in
 NoDup order -> In target order ->
 (forall id,(0<snd(stream id))%nat) ->
 lr_history_arrival_ordered (rr_natural_history (map stream (seq 0 n))) ->
 lr_cycle_maximal (1/rr_qnat(length order)) (rr_natural_history (map stream (seq 0 n))) lo hi ->
 lr_pending_service (rr_qnat(length order-1)+1) (1/rr_qnat(length order))
 {|lr_busy_base:=inject_Z lo;lr_busy_work:=unit_work (fun id=>rr_qnat(snd(stream id))) owner|}
 (unit_service (rr_request_credit stream others 0 target order) owner).
Proof.
 cbn zeta; intros Hnd Hin Hsizes Hordered Hmax.
 assert (Htheta:0<=rr_qnat(length order-1)) by (apply (rr_qnat_le 0); lia).
 assert (HN:0<rr_qnat(length order)).
 { unfold rr_qnat. change (inject_Z 0<inject_Z(Z.of_nat(length order))).
   rewrite <-Zlt_Qlt. destruct order; simpl in *; [contradiction|lia]. }
 assert (Hr:0<1/rr_qnat(length order)) by (apply Qlt_shift_div_l; lra).
 assert (Haccount:forall ids,unit_accounting (fun id=>rr_qnat(snd(stream id)))
 (rr_request_credit stream others 0 target order) ids).
 { intros ids id t Hmember. apply rr_request_credit_accounting; assumption. }
 apply lr_discrete_dense_one_tick; [exact Htheta|lra| | |].
 - intro t. generalize (filter (fun id=>rr_in_interval lo hi (fst(stream id))) (seq 0 n)) as ids.
   intros ids; induction ids as [|id ids IH]; simpl; [apply Qle_refl|].
   pose proof (rr_request_credit_accounting stream others 0 target order Hnd Hin Hsizes id t); lra.
 - intros; apply rr_owner_credit_monotone; assumption.
 - set (owner:=filter (fun id=>rr_in_interval lo hi (fst(stream id))) (seq 0 n)).
   replace owner with (owner++[]) at 2 by apply app_nil_r.
   eapply lr_cycle_owner_prefix_pending; try eassumption; try reflexivity.
   + apply Haccount.
   + rewrite app_nil_r. apply rr_original_stream_owner_service; try assumption.
     apply Forall_forall; intros request Hrequest.
     apply in_map_iff in Hrequest as [id [<- Hid]]; apply Hsizes.
Qed.
Print Assumptions rr_dense_owner_pending_service.
