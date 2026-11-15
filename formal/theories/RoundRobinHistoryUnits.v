(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Unit expansion of entire FIFO histories, with original request boundaries. *)
From Stdlib Require Import List Arith Lia Sorting.Permutation.
From WcetProof Require Import RoundRobinResource RoundRobinFIFO RoundRobinUnits
  RoundRobinComposition.
Import ListNotations.
Local Open Scope nat_scope.

Definition rr_expand_requests requests :=
  concat (map (fun request : nat*nat => repeat (fst request,1) (snd request)) requests).

Inductive rr_grouped_observations : nat -> list (nat*nat) -> list nat -> list (list nat) -> Prop :=
| RRGroupedNil clock : rr_grouped_observations clock [] [] []
| RRGroupedCons clock arrival size rest finish later units groups :
    length units = size -> 0 < size -> last units 0 = finish ->
    Forall (fun t => Nat.max clock arrival < t /\ t <= finish) units ->
    rr_grouped_observations finish rest later groups ->
    rr_grouped_observations clock ((arrival,size)::rest) (finish::later) (units::groups).

Lemma rr_after_nonempty units clock default :
  units <> [] -> rr_after clock units = last units default.
Proof.
  revert clock default. induction units as [|first rest IH]; intros clock default H; [contradiction|].
  destruct rest as [|next rest]; [reflexivity|].
  cbn [rr_after]. apply (IH first default); discriminate.
Qed.

Lemma rr_serve_population fuel others clock target order size elapsed final :
  rr_serve fuel others clock target order size = Some (elapsed,final) ->
  Permutation order final.
Proof.
  revert clock order size elapsed final.
  induction fuel; intros clock order size elapsed final H;
    destruct size; cbn [rr_serve] in H; try discriminate;
    try (inversion H; subst; reflexivity).
  destruct (rr_step _ order) as [[winner next]|] eqn:E; [|discriminate].
  destruct (rr_serve fuel others (S clock) target next
    (if Nat.eqb winner target then size else S size)) as [[e f]|] eqn:Er;
    [|discriminate]. inversion H; subst.
  eapply Permutation_trans; [eapply rr_population_preserved; exact E|].
  eapply IHfuel; exact Er.
Qed.

Theorem rr_history_unit_expansion requests others clock target order finishes final :
  Forall (fun request => 0 < snd request) requests ->
  NoDup order -> In target order ->
  rr_fifo requests others clock target order = Some (finishes,final) ->
  exists groups,
    rr_fifo (rr_expand_requests requests) others clock target order = Some (concat groups,final) /\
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
    destruct (rr_units_preserve_success _ _ _ _ _ _ _ _ Hnr Hir E)
      as [units [Hu Hlen]].
    destruct (rr_units_observations _ _ _ _ _ _ _ _ Hu) as [Hbounds Hlast].
    assert (Hnonempty : units <> []) by (intros He; rewrite He in Hlen; simpl in Hlen; lia).
    assert (Hclock : rr_after clock units = start+elapsed).
    { rewrite (rr_after_nonempty units clock start Hnonempty). exact Hlast. }
    assert (Hzero : last units 0 = start+elapsed).
    { rewrite <- (rr_after_nonempty units clock 0 Hnonempty). exact Hclock. }
    assert (Hunitrun : rr_fifo (repeat (arrival,1) size) others clock target order = Some (units,next)).
    { rewrite (rr_fifo_repeat_entry size others arrival clock target order Hsize).
      apply rr_units_fifo with (elapsed:=elapsed); [unfold start; lia|exact Hu]. }
    destruct (IH (start+elapsed) next later endorder Hrest Hnn Hinext Et)
      as [groups [Hexpanded Hobserved]].
    exists (units::groups); split.
    + change (rr_fifo (repeat (arrival,1) size ++ rr_expand_requests rest) others clock target order =
        Some (units ++ concat groups,endorder)).
      eapply rr_fifo_append; [exact Hunitrun|]. rewrite Hclock. exact Hexpanded.
    + econstructor; eauto.
Qed.
Print Assumptions rr_history_unit_expansion.
