(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Operational composition of unit-grant service. Fuel is only an execution
   budget; increasing it cannot alter a successful execution. *)
From Stdlib Require Import List Arith Lia Sorting.Permutation.
From WcetProof Require Import RoundRobinResource RoundRobinFIFO.
Import ListNotations.
Local Open Scope nat_scope.

Lemma rr_serve_zero fuel others clock target order :
  rr_serve fuel others clock target order 0 = Some (0,order).
Proof. destruct fuel; reflexivity. Qed.

Lemma rr_serve_more fuel extra others clock target order size elapsed final :
  rr_serve fuel others clock target order size = Some (elapsed,final) ->
  rr_serve (fuel+extra) others clock target order size = Some (elapsed,final).
Proof.
  revert clock order size elapsed final.
  induction fuel; intros clock order size elapsed final Hrun; destruct size.
  - rewrite rr_serve_zero in Hrun |- *. exact Hrun.
  - discriminate.
  - rewrite rr_serve_zero in Hrun |- *. exact Hrun.
  - cbn [Nat.add rr_serve] in Hrun |- *.
    destruct (rr_step _ order) as [[winner next]|] eqn:E; [|discriminate].
    destruct (rr_serve fuel others (S clock) target next
      (if Nat.eqb winner target then size else S size)) as [[e f]|] eqn:Er;
      [|discriminate]. inversion Hrun; subst.
    rewrite (IHfuel _ _ _ _ _ Er). reflexivity.
Qed.

Lemma rr_serve_fuel_unique first second others clock target order size e1 f1 e2 f2 :
  rr_serve first others clock target order size = Some (e1,f1) ->
  rr_serve second others clock target order size = Some (e2,f2) -> e1=e2 /\ f1=f2.
Proof.
  intros H1 H2. pose proof (rr_serve_more first second _ _ _ _ _ _ _ H1) as H.
  pose proof (rr_serve_more second first _ _ _ _ _ _ _ H2) as H'.
  rewrite Nat.add_comm in H. rewrite H in H'. inversion H'; auto.
Qed.

Theorem rr_serve_compose fuel1 fuel2 others clock target order size1 size2
    elapsed1 middle elapsed2 final :
  rr_serve fuel1 others clock target order size1 = Some (elapsed1,middle) ->
  rr_serve fuel2 others (clock+elapsed1) target middle size2 = Some (elapsed2,final) ->
  rr_serve (fuel1+fuel2) others clock target order (size1+size2) =
    Some (elapsed1+elapsed2,final).
Proof.
  revert clock order size1 elapsed1 middle.
  induction fuel1; intros clock order size1 elapsed1 middle Hfirst Hsecond.
  - destruct size1; [|discriminate]. cbn [rr_serve] in Hfirst.
    inversion Hfirst; subst. cbn. rewrite Nat.add_0_r in Hsecond. exact Hsecond.
  - destruct size1 as [|rest].
    + cbn [rr_serve] in Hfirst. inversion Hfirst; subst.
      rewrite Nat.add_0_r in Hsecond. cbn [Nat.add].
      replace (S (fuel1+fuel2)) with (fuel2 + S fuel1) by lia.
      eapply rr_serve_more; exact Hsecond.
    + cbn [rr_serve] in Hfirst.
      destruct (rr_step _ order) as [[winner next]|] eqn:E; [|discriminate].
      destruct (rr_serve fuel1 others (S clock) target next
        (if Nat.eqb winner target then rest else S rest)) as [[elapsed boundary]|] eqn:Er;
        [|discriminate]. inversion Hfirst; subst elapsed1 middle.
      cbn [Nat.add rr_serve]. rewrite E.
      replace (clock + S elapsed) with (S clock + elapsed) in Hsecond by lia.
      specialize (IHfuel1 (S clock) next _ _ _ Er Hsecond).
      destruct (Nat.eqb winner target); cbn [Nat.add] in IHfuel1 |- *;
        rewrite IHfuel1; reflexivity.
Qed.
Print Assumptions rr_serve_compose.
Print Assumptions rr_serve_fuel_unique.

(* Record each unit's actual completion, retaining the same global readiness
   function and rotating order. There is no idle arbitration between units. *)
Fixpoint rr_units size others clock target order
    : option (nat * list nat * list nat) :=
  match size with
  | 0 => Some (0,[],order)
  | S rest =>
    match rr_serve (length order) others clock target order 1 with
    | None => None
    | Some (elapsed,next) =>
      match rr_units rest others (clock+elapsed) target next with
      | None => None
      | Some (later,finishes,final) => Some (elapsed+later,(clock+elapsed)::finishes,final)
      end
    end
  end.

Theorem rr_units_execute size others clock target order :
  NoDup order -> In target order ->
  exists elapsed finishes final,
    rr_units size others clock target order = Some (elapsed,finishes,final) /\
    rr_serve (length order*size) others clock target order size = Some (elapsed,final) /\
    length finishes = size /\ Permutation order final.
Proof.
  revert clock order. induction size as [|size IH]; intros clock order Hnd Hin.
  - exists 0,[],order. split; [reflexivity|]. split.
    + apply rr_serve_zero.
    + split; [reflexivity|reflexivity].
  - destruct (rr_request_tight_completion others clock target order 1 Hnd Hin)
      as [first [next [Hfirst [Hbound Hnext]]]].
    rewrite Nat.mul_1_r in Hfirst.
    assert (Hndnext : NoDup next) by (eapply Permutation_NoDup; eauto).
    assert (Hinnext : In target next) by (eapply Permutation_in; eauto).
    destruct (IH (clock+first) next Hndnext Hinnext)
      as [later [finishes [final [Hunits [Hlater [Hlength Hfinal]]]]]].
    exists (first+later),((clock+first)::finishes),final.
    split.
    + cbn [rr_units]. rewrite Hfirst, Hunits. reflexivity.
    + split.
      * pose proof (rr_serve_compose (length order) (length next*size)
          others clock target order 1 size first next later final Hfirst Hlater) as H.
        pose proof (Permutation_length Hnext) as E.
        replace (length order*S size) with (length order + length next*size) by nia.
        exact H.
      * split; [simpl; lia|eapply Permutation_trans; eauto].
Qed.

Theorem rr_units_preserve_success fuel size others clock target order elapsed final :
  NoDup order -> In target order ->
  rr_serve fuel others clock target order size = Some (elapsed,final) ->
  exists finishes, rr_units size others clock target order = Some (elapsed,finishes,final) /\
    length finishes = size.
Proof.
  intros Hnd Hin Hrun.
  destruct (rr_units_execute size others clock target order Hnd Hin)
    as [e [fs [f [Hu [Hs [Hl Hp]]]]]].
  destruct (rr_serve_fuel_unique _ _ _ _ _ _ _ _ _ _ _ Hrun Hs) as [-> ->].
  exists fs; auto.
Qed.

Lemma rr_serve_positive_elapsed fuel others clock target order size elapsed final :
  0 < size -> rr_serve fuel others clock target order size = Some (elapsed,final) ->
  0 < elapsed.
Proof.
  destruct size; [lia|]. destruct fuel; [discriminate|].
  cbn [rr_serve]. destruct (rr_step _ order) as [[winner next]|]; [|discriminate].
  destruct (rr_serve _ _ _ _ _ _) as [[e f]|]; intros H E; inversion E; lia.
Qed.

Theorem rr_units_observations size others clock target order elapsed finishes final :
  rr_units size others clock target order = Some (elapsed,finishes,final) ->
  Forall (fun finish => clock < finish /\ finish <= clock+elapsed) finishes /\
  last finishes clock = clock+elapsed.
Proof.
  revert clock order elapsed finishes final.
  induction size as [|size IH]; intros clock order elapsed finishes final Hrun.
  - cbn [rr_units] in Hrun. inversion Hrun; subst. split; [constructor|simpl; lia].
  - cbn [rr_units] in Hrun.
    destruct (rr_serve (length order) others clock target order 1) as [[first next]|] eqn:E;
      [|discriminate].
    destruct (rr_units size others (clock+first) target next) as [[[later fs] lastorder]|] eqn:Et;
      [|discriminate]. inversion Hrun; subst elapsed finishes final.
    pose proof (rr_serve_positive_elapsed (length order) others clock target order 1 first next ltac:(lia) E) as Hfirst.
    destruct (IH _ _ _ _ _ Et) as [Hbounds Hlast].
    split.
    + constructor; [split; lia|]. apply Forall_forall. intros f Hin.
      apply Forall_forall with (x:=f) in Hbounds; [lia|exact Hin].
    + destruct fs as [|f fs].
      * simpl in Hlast |- *. lia.
      * change (last (f::fs) clock = clock+(first+later)).
        (* The default of last is irrelevant for a nonempty tail. *)
        assert (Edefault : forall (xs : list nat) x d1 d2, last (x::xs) d1 = last (x::xs) d2).
        { intros xs. induction xs as [|a xs IHxs]; intros x d1 d2; [reflexivity|].
          change (last (a::xs) d1 = last (a::xs) d2). apply IHxs. }
        rewrite (Edefault fs f clock (clock+first)), Hlast. lia.
Qed.
Print Assumptions rr_units_execute.
Print Assumptions rr_units_preserve_success.
Print Assumptions rr_units_observations.

Lemma rr_units_fifo size others arrival clock target order elapsed finishes final :
  arrival <= clock ->
  rr_units size others clock target order = Some (elapsed,finishes,final) ->
  rr_fifo (repeat (arrival,1) size) others clock target order = Some (finishes,final).
Proof.
  revert clock order elapsed finishes final.
  induction size as [|size IH]; intros clock order elapsed finishes final Harrival Hrun.
  - cbn [rr_units] in Hrun. inversion Hrun; subst. reflexivity.
  - cbn [rr_units] in Hrun.
    destruct (rr_serve (length order) others clock target order 1) as [[first next]|] eqn:E;
      [|discriminate].
    destruct (rr_units size others (clock+first) target next) as [[[later fs] lastorder]|] eqn:Et;
      [|discriminate]. inversion Hrun; subst.
    cbn [repeat rr_fifo]. rewrite Nat.max_l by exact Harrival.
    rewrite Nat.sub_diag. cbn [rr_idle]. rewrite Nat.mul_1_r, E.
    rewrite (IH (clock+first) next later fs final ltac:(lia) Et). reflexivity.
Qed.

Lemma rr_fifo_repeat_entry size others arrival clock target order :
  0 < size ->
  rr_fifo (repeat (arrival,1) size) others clock target order =
  rr_fifo (repeat (arrival,1) size) others (Nat.max clock arrival) target
    (rr_idle (Nat.max clock arrival-clock) others clock target order).
Proof.
  destruct size; [lia|]. intros H. cbn [repeat rr_fifo].
  rewrite (Nat.max_l (Nat.max clock arrival) arrival ltac:(lia)).
  rewrite Nat.sub_diag. cbn [rr_idle]. reflexivity.
Qed.

Theorem rr_request_unit_expansion size others arrival clock target order :
  0 < size -> NoDup order -> In target order ->
  exists elapsed finishes final,
    rr_fifo [(arrival,size)] others clock target order =
      Some ([Nat.max clock arrival+elapsed],final) /\
    rr_fifo (repeat (arrival,1) size) others clock target order = Some (finishes,final) /\
    length finishes = size /\
    last finishes (Nat.max clock arrival) = Nat.max clock arrival+elapsed /\
    Forall (fun finish => Nat.max clock arrival < finish /\
      finish <= Nat.max clock arrival+elapsed) finishes.
Proof.
  intros Hsize Hnd Hin.
  set (start := Nat.max clock arrival).
  set (ready := rr_idle (start-clock) others clock target order).
  assert (Hperm : Permutation order ready) by apply rr_idle_population.
  assert (Hndready : NoDup ready) by (eapply Permutation_NoDup; eauto).
  assert (Hinready : In target ready) by (eapply Permutation_in; eauto).
  destruct (rr_units_execute size others start target ready Hndready Hinready)
    as [elapsed [finishes [final [Hunits [Hserve [Hlen Hfinal]]]]]].
  destruct (rr_units_observations _ _ _ _ _ _ _ _ Hunits) as [Hbounds Hlast].
  exists elapsed,finishes,final. split.
  - cbn [rr_fifo]. fold start ready. rewrite Hserve. reflexivity.
  - split.
    + rewrite (rr_fifo_repeat_entry size others arrival clock target order Hsize).
      eapply rr_units_fifo; [unfold start; lia|exact Hunits].
    + repeat split; assumption.
Qed.
Print Assumptions rr_units_fifo.
Print Assumptions rr_request_unit_expansion.
