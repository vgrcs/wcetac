(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Executable original-request groups of actual RR unit observations. *)
From Stdlib Require Import List Arith Lia Sorting.Permutation.
From WcetProof Require Import RoundRobinResource RoundRobinFIFO RoundRobinUnits
  RoundRobinHistoryUnits RoundRobinUnitAccounting.
Import ListNotations.
Local Open Scope nat_scope.

Fixpoint rr_observed_fifo requests others clock target order
    : option (list (list nat) * list nat) :=
  match requests with
  | [] => Some ([],order)
  | (arrival,size)::rest =>
    let start := Nat.max clock arrival in
    let ready := rr_idle (start-clock) others clock target order in
    match rr_units size others start target ready with
    | None => None
    | Some (elapsed,units,next) =>
      match rr_observed_fifo rest others (start+elapsed) target next with
      | None => None | Some (groups,final) => Some (units::groups,final) end
    end
  end.

Theorem rr_observed_fifo_from_execution requests others clock target order finishes final :
  Forall (fun request => 0 < snd request) requests ->
  NoDup order -> In target order ->
  rr_fifo requests others clock target order = Some (finishes,final) ->
  exists groups,
    rr_observed_fifo requests others clock target order = Some (groups,final) /\
    rr_grouped_observations clock requests finishes groups.
Proof.
  revert clock order finishes final.
  induction requests as [|[arrival size] rest IH];
    intros clock order finishes final Hsizes Hnd Hin Hrun.
  - cbn [rr_fifo] in Hrun. inversion Hrun; subst. exists []; split; [reflexivity|constructor].
  - inversion Hsizes as [|request rs Hsize Hrest]; subst. cbn in Hsize.
    set (start := Nat.max clock arrival).
    set (ready := rr_idle (start-clock) others clock target order).
    cbn [rr_fifo] in Hrun. fold start ready in Hrun.
    destruct (rr_serve (length ready*size) others start target ready size)
      as [[elapsed next]|] eqn:E; [|discriminate].
    destruct (rr_fifo rest others (start+elapsed) target next)
      as [[later endorder]|] eqn:Et; [|discriminate].
    inversion Hrun; subst finishes final.
    assert (Hp : Permutation order ready) by apply rr_idle_population.
    assert (Hnr : NoDup ready) by (eapply Permutation_NoDup; eauto).
    assert (Hir : In target ready) by (eapply Permutation_in; eauto).
    pose proof (rr_serve_population _ _ _ _ _ _ _ _ E) as Hnext.
    assert (Hnn : NoDup next) by (eapply Permutation_NoDup; eauto).
    assert (Hinext : In target next) by (eapply Permutation_in; eauto).
    destruct (rr_units_preserve_success _ _ _ _ _ _ _ _ Hnr Hir E) as [units [Hu Hlen]].
    destruct (rr_units_observations _ _ _ _ _ _ _ _ Hu) as [Hbounds Hlast].
    assert (Hnonempty : units <> []) by (intros He; rewrite He in Hlen; simpl in Hlen; lia).
    assert (Hzero : last units 0 = start+elapsed).
    { rewrite <- (rr_after_nonempty units clock 0 Hnonempty).
      rewrite (rr_after_nonempty units clock start Hnonempty). exact Hlast. }
    destruct (IH (start+elapsed) next later endorder Hrest Hnn Hinext Et)
      as [groups [Hobserved Hobs]].
    exists (units::groups); split.
    + cbn [rr_observed_fifo]. fold start ready. rewrite Hu,Hobserved. reflexivity.
    + econstructor; eauto.
Qed.

Theorem rr_observed_fifo_prefix prefix suffix others clock target order groups final :
  rr_observed_fifo (prefix++suffix) others clock target order = Some (groups,final) ->
  exists earlier boundary,
    rr_observed_fifo prefix others clock target order = Some (earlier,boundary) /\
    firstn (length prefix) groups = earlier.
Proof.
  revert clock order groups final.
  induction prefix as [|[arrival size] rest IH]; intros clock order groups final Hrun.
  - exists [],order; split; reflexivity.
  - cbn [app rr_observed_fifo] in Hrun |- *.
    destruct (rr_units _ _ _ _ _) as [[[elapsed units] next]|] eqn:E; [|discriminate].
    destruct (rr_observed_fifo (rest++suffix) others _ target next)
      as [[later lastorder]|] eqn:Et; [|discriminate]. inversion Hrun; subst.
    destruct (IH _ _ _ _ Et) as [earlier [boundary [He Hprefix]]].
    exists (units::earlier),boundary. rewrite He. split; [reflexivity|simpl; rewrite Hprefix; reflexivity].
Qed.
Print Assumptions rr_observed_fifo_from_execution.
Print Assumptions rr_observed_fifo_prefix.

From WcetProof Require Import RoundRobinComposition.
Lemma rr_units_count size others clock target order elapsed units final :
  rr_units size others clock target order = Some (elapsed,units,final) -> length units = size.
Proof.
  revert clock order elapsed units final. induction size; intros clock order elapsed units final Hrun.
  - cbn [rr_units] in Hrun. inversion Hrun; reflexivity.
  - cbn [rr_units] in Hrun.
    destruct (rr_serve _ _ _ _ _ _) as [[first next]|] eqn:E; [|discriminate].
    destruct (rr_units size others _ target next) as [[[later fs] endorder]|] eqn:Et;
      [|discriminate]. inversion Hrun; subst; simpl. f_equal. eapply IHsize; exact Et.
Qed.

Theorem rr_observed_fifo_expanded requests others clock target order groups final :
  Forall (fun request => 0 < snd request) requests ->
  rr_observed_fifo requests others clock target order = Some (groups,final) ->
  rr_fifo (rr_expand_requests requests) others clock target order = Some (concat groups,final).
Proof.
  revert clock order groups final. induction requests as [|[arrival size] rest IH];
    intros clock order groups final Hsizes Hrun.
  - cbn [rr_observed_fifo] in Hrun. inversion Hrun; reflexivity.
  - inversion Hsizes as [|r rs Hsize Hrest]; subst. cbn in Hsize.
    set (start := Nat.max clock arrival).
    set (ready := rr_idle (start-clock) others clock target order).
    cbn [rr_observed_fifo] in Hrun. fold start ready in Hrun.
    destruct (rr_units size others start target ready) as [[[elapsed units] next]|] eqn:E;
      [|discriminate].
    destruct (rr_observed_fifo rest others (start+elapsed) target next) as [[later endorder]|] eqn:Et;
      [|discriminate]. inversion Hrun; subst groups final.
    pose proof (rr_units_count _ _ _ _ _ _ _ _ E) as Hlen.
    destruct (rr_units_observations _ _ _ _ _ _ _ _ E) as [_ Hlast].
    assert (Hnonempty : units <> []) by (intros He; rewrite He in Hlen; simpl in Hlen; lia).
    assert (Hclock : rr_after clock units = start+elapsed).
    { rewrite (rr_after_nonempty units clock start Hnonempty). exact Hlast. }
    change (rr_fifo (repeat (arrival,1) size ++ rr_expand_requests rest) others clock target order =
      Some (units++concat later,endorder)).
    eapply rr_fifo_append.
    + rewrite (rr_fifo_repeat_entry size others arrival clock target order Hsize).
      eapply rr_units_fifo; [unfold start; lia|exact E].
    + rewrite Hclock. eapply IH; eauto.
Qed.
Print Assumptions rr_observed_fifo_expanded.
