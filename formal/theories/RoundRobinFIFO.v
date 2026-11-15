(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Executable repeated FIFO requests over the unit-grant RR resource.
   Idle intervals execute arbitration for other clients; neither the rotating
   order nor the global clock is reset between selected-client requests. *)
From Stdlib Require Import List Sorting.Permutation Arith ZArith Lia QArith Qminmax Lqa.
From WcetProof Require Import RoundRobinResource LRArithmetic.
Import ListNotations.
Local Open Scope nat_scope.

Fixpoint rr_idle cycles others clock target order :=
  match cycles with
  | 0 => order
  | S rest =>
    let next := match rr_step (fun c => negb (Nat.eqb c target) && others clock c) order with
      | None => order | Some (_,next) => next end in
    rr_idle rest others (S clock) target next
  end.
Lemma rr_idle_population cycles others clock target order :
  Permutation order (rr_idle cycles others clock target order).
Proof.
  revert clock order. induction cycles; intros; simpl; [reflexivity|].
  destruct (rr_step _ order) as [[winner next]|] eqn:E.
  - eapply Permutation_trans; [eapply rr_population_preserved; exact E|apply IHcycles].
  - apply IHcycles.
Qed.

(* Each entry contains an arrival boundary and an integral unit count. *)
Fixpoint rr_fifo (requests : list (nat * nat)) others clock target order
    : option (list nat * list nat) :=
  match requests with
  | [] => Some ([],order)
  | (arrival,size)::rest =>
    let start := Nat.max clock arrival in
    let ready := rr_idle (start-clock) others clock target order in
    match rr_serve (length ready * size) others start target ready size with
    | None => None
    | Some (elapsed,next) =>
      let finish := start+elapsed in
      match rr_fifo rest others finish target next with
      | None => None | Some (finishes,final) => Some (finish::finishes,final) end
    end
  end.
Local Open Scope Q_scope.
Fixpoint rr_envelopes population previous requests : list Q :=
  match requests with
  | [] => []
  | (arrival,size)::rest =>
    let bound := lr_finish (rr_qnat (population-1)) (1/rr_qnat population)
      (rr_qnat arrival) previous (rr_qnat size) in
    bound :: rr_envelopes population bound rest
  end.

Lemma rr_completion_envelope population clock arrival elapsed size previous :
  (0 < population)%nat -> rr_qnat clock <= previous ->
  (elapsed <= population*size)%nat ->
  rr_qnat (Nat.max clock arrival + elapsed) <=
    lr_finish (rr_qnat (population-1)) (1/rr_qnat population)
      (rr_qnat arrival) previous (rr_qnat size).
Proof.
  intros Hpop Hprevious Helapsed.
  assert (HN : 0 < rr_qnat population).
  { change (rr_qnat 0 < rr_qnat population). unfold rr_qnat.
    rewrite <- Zlt_Qlt. apply Nat2Z.inj_lt; exact Hpop. }
  assert (Htheta : 0 <= rr_qnat (population-1)) by (apply (rr_qnat_le 0); lia).
  apply rr_qnat_le in Helapsed. rewrite rr_qnat_mul in Helapsed.
  rewrite rr_qnat_add. unfold lr_finish.
  setoid_replace (rr_qnat size / (1/rr_qnat population))
    with (rr_qnat population * rr_qnat size) by (field; lra).
  pose proof (Q.le_max_l (rr_qnat arrival + rr_qnat (population-1)) previous).
  pose proof (Q.le_max_r (rr_qnat arrival + rr_qnat (population-1)) previous).
  destruct (Nat.le_ge_cases clock arrival) as [Horder|Horder].
  - rewrite Nat.max_r by exact Horder. lra.
  - rewrite Nat.max_l by exact Horder. lra.
Qed.

Theorem rr_fifo_completion requests others clock target order previous :
  NoDup order -> In target order -> rr_qnat clock <= previous ->
  exists finishes final,
    rr_fifo requests others clock target order = Some (finishes,final) /\
    Forall2 (fun actual bound => rr_qnat actual <= bound) finishes
      (rr_envelopes (length order) previous requests) /\
    Permutation order final.
Proof.
  revert clock order previous. induction requests as [|[arrival size] rest IH];
    intros clock order previous Hnd Hin Hprevious.
  - exists [],order; split; [reflexivity|]. split; [constructor|reflexivity].
  - set (start := Nat.max clock arrival).
    set (ready := rr_idle (start-clock) others clock target order).
    assert (Hready : Permutation order ready) by apply rr_idle_population.
    pose proof (Permutation_length Hready) as Hlength.
    assert (Hreadynd : NoDup ready) by (eapply Permutation_NoDup; eauto).
    assert (Hreadyin : In target ready) by (eapply Permutation_in; eauto).
    destruct (rr_request_tight_completion others start target ready size Hreadynd Hreadyin)
      as [elapsed [next [Hserve [Hbound Hnext]]]].
    set (finish := (start+elapsed)%nat).
    set (bound := lr_finish (rr_qnat (length order-1)) (1/rr_qnat (length order))
      (rr_qnat arrival) previous (rr_qnat size)).
    assert (Hfinish : rr_qnat finish <= bound).
    { apply rr_completion_envelope; [pose proof (rr_rank_bound _ _ Hin); lia|exact Hprevious|].
      rewrite Hlength. exact Hbound. }
    assert (Hnextnd : NoDup next) by (eapply Permutation_NoDup; eauto).
    assert (Hnextin : In target next) by (eapply Permutation_in; eauto).
    destruct (IH finish next bound Hnextnd Hnextin Hfinish)
      as [finishes [final [Hrun [Hbounds Hfinal]]]].
    exists (finish::finishes),final. split.
    + cbn [rr_fifo]. fold start ready. rewrite Hserve. fold finish. rewrite Hrun. reflexivity.
    + split.
      * cbn [rr_envelopes]. fold bound. constructor; [exact Hfinish|].
        pose proof (Permutation_length Hnext). rewrite Hlength, H; exact Hbounds.
      * eapply Permutation_trans; [exact Hready|]. eapply Permutation_trans; eauto.
Qed.
Print Assumptions rr_idle_population.
Print Assumptions rr_fifo_completion.

(* Appending later requests cannot revise an earlier operational departure.
   Both executions use the same global readiness function and initial state. *)
Theorem rr_fifo_prefix_stable prefix suffix others clock target order finishes final :
  rr_fifo (prefix ++ suffix) others clock target order = Some (finishes,final) ->
  exists earlier boundary,
    rr_fifo prefix others clock target order = Some (earlier,boundary) /\
    firstn (length prefix) finishes = earlier.
Proof.
  revert clock order finishes final. induction prefix as [|[arrival size] rest IH];
    intros clock order finishes final Hrun.
  - exists [],order; split; reflexivity.
  - cbn [app rr_fifo] in Hrun |- *.
    destruct (rr_serve _ _ _ _ _ _) as [[elapsed next]|] eqn:E; [|discriminate].
    destruct (rr_fifo (rest ++ suffix) others _ target next) as [[tail last]|] eqn:Et;
      [|discriminate]. inversion Hrun; subst finishes final.
    destruct (IH _ _ _ _ Et) as [earlier [boundary [He Hfirst]]].
    exists ((Nat.max clock arrival+elapsed)%nat::earlier),boundary.
    rewrite He. split; [reflexivity|simpl; rewrite Hfirst; reflexivity].
Qed.

Lemma rr_envelopes_length population previous requests :
  length (rr_envelopes population previous requests) = length requests.
Proof.
  revert previous. induction requests as [|[a s] rest IH]; intros; simpl; auto.
Qed.
Lemma rr_bound_nth finishes bounds k bound :
  Forall2 (fun actual upper => rr_qnat actual <= upper) finishes bounds ->
  nth_error bounds k = Some bound ->
  exists actual, nth_error finishes k = Some actual /\ rr_qnat actual <= bound.
Proof.
  intros H. revert k bound. induction H; intros k bound E; destruct k; simpl in *;
    try discriminate.
  - inversion E; subst. eexists; split; [reflexivity|assumption].
  - eapply IHForall2; eauto.
Qed.

(* The kth operational departure is defined on its own prefix. Prefix
   stability makes these events compatible with every later finite run. *)
Definition rr_fifo_stream_departure stream others clock target order k finish :=
  exists finishes final,
    rr_fifo (map stream (seq 0 (S k))) others clock target order = Some (finishes,final) /\
    nth_error finishes k = Some finish.

Theorem rr_fifo_stream_completion stream others clock target order previous k bound :
  NoDup order -> In target order -> rr_qnat clock <= previous ->
  nth_error (rr_envelopes (length order) previous (map stream (seq 0 (S k)))) k = Some bound ->
  exists finish, rr_fifo_stream_departure stream others clock target order k finish /\
    rr_qnat finish <= bound.
Proof.
  intros Hnd Hin Hprevious Hbound.
  destruct (rr_fifo_completion (map stream (seq 0 (S k))) others clock target order previous
    Hnd Hin Hprevious) as [finishes [final [Hrun [Hbounds Hperm]]]].
  destruct (rr_bound_nth _ _ _ _ Hbounds Hbound) as [finish [Hnth Hle]].
  exists finish; split; [exists finishes,final; auto|exact Hle].
Qed.
Print Assumptions rr_fifo_prefix_stable.
Print Assumptions rr_fifo_stream_completion.

Theorem rr_fifo_every_stream_request_completes stream others clock target order previous :
  NoDup order -> In target order -> rr_qnat clock <= previous ->
  forall k, exists finish bound,
    nth_error (rr_envelopes (length order) previous (map stream (seq 0 (S k)))) k = Some bound /\
    rr_fifo_stream_departure stream others clock target order k finish /\
    rr_qnat finish <= bound.
Proof.
  intros Hnd Hin Hprevious k.
  destruct (nth_error (rr_envelopes (length order) previous (map stream (seq 0 (S k)))) k)
    as [bound|] eqn:E.
  - destruct (rr_fifo_stream_completion stream others clock target order previous k bound
      Hnd Hin Hprevious E) as [finish [Hf Hb]]. exists finish,bound; auto.
  - apply nth_error_None in E.
    rewrite rr_envelopes_length, length_map, length_seq in E. lia.
Qed.
Print Assumptions rr_fifo_every_stream_request_completes.
