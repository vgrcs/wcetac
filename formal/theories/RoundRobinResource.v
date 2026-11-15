(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Work-conserving unit-grant round robin. Idle clients are skipped within
   the arbitration step; one chosen client receives one unit in that cycle.
   The ordered client list is rotated after the winner, not advanced by a
   time-division table. Client identities and population are fixed. *)
From Stdlib Require Import List Sorting.Permutation Arith ZArith Lia Bool QArith Qminmax Lqa.
Import ListNotations.
Local Open Scope nat_scope.

Fixpoint rr_pick (pending : nat -> bool) (order : list nat)
    : option (list nat * nat * list nat) :=
  match order with
  | [] => None
  | x :: xs => if pending x then Some ([],x,xs)
      else match rr_pick pending xs with
        | None => None
        | Some (before,winner,after) => Some (x::before,winner,after)
        end
  end.
Definition rr_step pending order :=
  match rr_pick pending order with
  | None => None
  | Some (before,winner,after) => Some (winner,after ++ before ++ [winner])
  end.

Lemma rr_pick_spec pending order before winner after :
  rr_pick pending order = Some (before,winner,after) ->
  order = before ++ winner :: after /\ pending winner = true /\
  Forall (fun x => pending x = false) before.
Proof.
  revert before winner after. induction order as [|x xs IH]; intros before winner after H;
    simpl in H; [discriminate|].
  destruct (pending x) eqn:Hx.
  - inversion H; subst. repeat split; auto.
  - destruct (rr_pick pending xs) as [[[b w] a]|] eqn:E; [|discriminate].
    inversion H; subst. destruct (IH _ _ _ eq_refl) as [He [Hw Hb]].
    split; [simpl; rewrite He; reflexivity|]. split; [exact Hw|constructor; assumption].
Qed.
Lemma rr_pick_none pending order :
  rr_pick pending order = None -> Forall (fun x => pending x = false) order.
Proof.
  induction order as [|x xs IH]; simpl; intros H; [constructor|].
  destruct (pending x) eqn:E; [discriminate|].
  destruct (rr_pick pending xs) as [[[b w] a]|] eqn:Er; [discriminate|].
  constructor; [exact E|apply IH; reflexivity].
Qed.
Theorem rr_pending_progress pending order target :
  In target order -> pending target = true ->
  exists winner next, rr_step pending order = Some (winner,next).
Proof.
  intros Hin Hp. unfold rr_step. destruct (rr_pick pending order) as [[[b w] a]|] eqn:E.
  - eauto.
  - pose proof (rr_pick_none _ _ E) as H. apply Forall_forall with (x:=target) in H;
      [congruence|exact Hin].
Qed.
Theorem rr_population_preserved pending order winner next :
  rr_step pending order = Some (winner,next) ->
  Permutation order next.
Proof.
  unfold rr_step. destruct (rr_pick pending order) as [[[b w] a]|] eqn:E; [|discriminate].
  intros H; inversion H; subst.
  destruct (rr_pick_spec _ _ _ _ _ E) as [-> _].
  change (Permutation (b ++ [winner] ++ a) (a ++ b ++ [winner])).
  rewrite (app_assoc b [winner] a). apply Permutation_app_comm.
Qed.

Fixpoint rr_rank target order :=
  match order with [] => 0 | x::xs => if Nat.eqb target x then 0 else S (rr_rank target xs) end.
Lemma rr_rank_app target before after :
  ~ In target before -> rr_rank target (before ++ after) = length before + rr_rank target after.
Proof.
  induction before as [|x xs IH]; simpl; intros H; [reflexivity|].
  destruct (Nat.eqb target x) eqn:E.
  - apply Nat.eqb_eq in E; subst; exfalso; apply H; auto.
  - rewrite IH; [reflexivity|intro Hi; apply H; auto].
Qed.
Lemma rr_rank_present_app target before after :
  In target before -> rr_rank target (before ++ after) = rr_rank target before.
Proof.
  induction before as [|x xs IH]; simpl; intros H; [contradiction|].
  destruct (Nat.eqb target x) eqn:E; [reflexivity|].
  destruct H as [<-|H]; [rewrite Nat.eqb_refl in E; discriminate|]. rewrite IH; auto.
Qed.
Lemma rr_rank_bound target order : In target order -> rr_rank target order < length order.
Proof.
  induction order as [|x xs IH]; simpl; intros H; [contradiction|].
  destruct (Nat.eqb target x) eqn:E; [lia|].
  destruct H as [<-|H]; [rewrite Nat.eqb_refl in E; discriminate|]. specialize (IH H); lia.
Qed.

(* A pending target either wins or moves strictly closer to the head.
   The inequality accounts for a whole cycle, including a target grant. *)
Theorem rr_round_credit pending order target winner next :
  NoDup order -> In target order -> pending target = true ->
  rr_step pending order = Some (winner,next) ->
  S (rr_rank target next) <=
    rr_rank target order + if Nat.eqb winner target then length order else 0.
Proof.
  intros Hnd Hin Hp Hstep.
  unfold rr_step in Hstep. destruct (rr_pick pending order) as [[[b w] a]|] eqn:E;
    [|discriminate]. inversion Hstep; subst winner next.
  destruct (rr_pick_spec _ _ _ _ _ E) as [He [Hw Hb]].
  assert (Hnot : ~ In target b).
  { intro H. apply Forall_forall with (x:=target) in Hb; [congruence|exact H]. }
  destruct (Nat.eqb w target) eqn:Ewt.
  - apply Nat.eqb_eq in Ewt; subst w.
    assert (Hnext : In target (a ++ b ++ [target])).
    { apply in_or_app; right; apply in_or_app; right; simpl; auto. }
    pose proof (rr_rank_bound _ _ Hnext) as Hbound.
    rewrite He, !length_app in *. simpl in *. lia.
  - assert (Htail : In target a).
    { rewrite He in Hin. apply in_app_or in Hin as [H|[H|H]];
        [contradiction|subst; rewrite Nat.eqb_refl in Ewt; discriminate|exact H]. }
    rewrite rr_rank_present_app by exact Htail.
    rewrite He, rr_rank_app by exact Hnot. simpl.
    assert (Et : Nat.eqb target w = false) by (rewrite Nat.eqb_sym; exact Ewt).
    rewrite Et. lia.
Qed.

Inductive rr_backlogged (target : nat) : list nat -> nat -> nat -> list nat -> Prop :=
| RRBackloggedZero order : rr_backlogged target order 0 0 order
| RRBackloggedStep pending order winner next cycles grants final :
    pending target = true -> rr_step pending order = Some (winner,next) ->
    rr_backlogged target next cycles grants final ->
    rr_backlogged target order (S cycles)
      ((if Nat.eqb winner target then 1 else 0) + grants) final.

Theorem rr_backlogged_credit target order cycles grants final :
  rr_backlogged target order cycles grants final ->
  NoDup order -> In target order ->
  cycles + rr_rank target final <= rr_rank target order + length order * grants.
Proof.
  intros Hrun. induction Hrun as [order|pending order winner next cycles grants final Hp Hstep Hrun IH];
    intros Hnd Hin; [lia|].
  pose proof (rr_population_preserved _ _ _ _ Hstep) as Hperm.
  assert (Hnextnd : NoDup next) by (eapply Permutation_NoDup; eauto).
  assert (Hnextin : In target next) by (eapply Permutation_in; eauto).
  specialize (IH Hnextnd Hnextin).
  pose proof (rr_round_credit _ _ _ _ _ Hnd Hin Hp Hstep) as Hcredit.
  pose proof (Permutation_length Hperm) as Hlength.
  destruct (Nat.eqb winner target); simpl in *; nia.
Qed.

Definition rr_qnat n := inject_Z (Z.of_nat n).
Local Open Scope Q_scope.
Lemma rr_qnat_add n m : rr_qnat (n+m) == rr_qnat n + rr_qnat m.
Proof. unfold rr_qnat. rewrite Nat2Z.inj_add, inject_Z_plus; reflexivity. Qed.
Lemma rr_qnat_mul n m : rr_qnat (n*m) == rr_qnat n * rr_qnat m.
Proof. unfold rr_qnat. rewrite Nat2Z.inj_mul, inject_Z_mult; reflexivity. Qed.
Lemma rr_qnat_le n m : (n <= m)%nat -> rr_qnat n <= rr_qnat m.
Proof. intros H; unfold rr_qnat; rewrite <- Zle_Qle; apply Nat2Z.inj_le; exact H. Qed.

(* Lower service curve over every continuously backlogged interval. A service
   unit granted in a cycle is observed at its end boundary. *)
Theorem rr_backlogged_lr_service target order cycles grants final :
  rr_backlogged target order cycles grants final ->
  NoDup order -> In target order ->
  Qmax 0 ((1 / rr_qnat (length order)) *
    (rr_qnat cycles - rr_qnat (length order - 1))) <= rr_qnat grants.
Proof.
  intros Hrun Hnd Hin.
  pose proof (rr_backlogged_credit _ _ _ _ _ Hrun Hnd Hin) as Hcredit.
  pose proof (rr_rank_bound _ _ Hin) as Hrank.
  assert (Hpopulation : (0 < length order)%nat) by lia.
  assert (Hnat : (cycles <= length order - 1 + length order * grants)%nat) by nia.
  pose proof (rr_qnat_le _ _ Hnat) as Hq.
  rewrite rr_qnat_add, rr_qnat_mul in Hq.
  assert (HN : 0 < rr_qnat (length order)).
  { change (rr_qnat 0 < rr_qnat (length order)). unfold rr_qnat.
    rewrite <- Zlt_Qlt. apply Nat2Z.inj_lt; exact Hpopulation. }
  assert (Hg : 0 <= rr_qnat grants) by (apply (rr_qnat_le 0 grants); lia).
  apply Q.max_lub; [exact Hg|].
  assert (Hidentity : rr_qnat (length order) *
    ((1 / rr_qnat (length order)) * (rr_qnat cycles - rr_qnat (length order - 1))) ==
      rr_qnat cycles - rr_qnat (length order - 1)) by (field; lra).
  nra.
Qed.
Print Assumptions rr_pending_progress.
Print Assumptions rr_population_preserved.
Print Assumptions rr_backlogged_lr_service.

Local Open Scope nat_scope.
(* A selected client's FIFO head request remains pending until all its units
   are granted. Other clients may change readiness arbitrarily each cycle.
   Completion is the returned cycle boundary, not an assumed departure. *)
Fixpoint rr_serve fuel (others : nat -> nat -> bool) clock target order remaining
    : option (nat * list nat) :=
  match remaining with
  | 0 => Some (0,order)
  | S rest => match fuel with
    | 0 => None
    | S budget =>
      match rr_step (fun client => Nat.eqb client target || others clock client) order with
      | None => None
      | Some (winner,next) =>
        match rr_serve budget others (S clock) target next
          (if Nat.eqb winner target then rest else remaining) with
        | None => None
        | Some (elapsed,final) => Some (S elapsed,final)
        end
      end
    end
  end.

Theorem rr_serve_terminates fuel others clock target order remaining :
  NoDup order -> In target order ->
  length order * remaining + rr_rank target order <= fuel ->
  exists elapsed final, rr_serve fuel others clock target order remaining = Some (elapsed,final) /\
    elapsed <= fuel /\ Permutation order final.
Proof.
  revert clock order remaining. induction fuel as [|fuel IH]; intros clock order remaining Hnd Hin Hbudget.
  - destruct remaining as [|rest].
    + exists 0,order; repeat split; auto.
    + pose proof (rr_rank_bound _ _ Hin). simpl in Hbudget. nia.
  - destruct remaining as [|rest].
    + exists 0,order; repeat split; auto; lia.
    + set (pending := fun client => Nat.eqb client target || others clock client).
      assert (Hp : pending target = true) by (unfold pending; rewrite Nat.eqb_refl; reflexivity).
      destruct (rr_pending_progress pending order target Hin Hp) as [winner [next Hstep]].
      pose proof (rr_population_preserved _ _ _ _ Hstep) as Hperm.
      pose proof (Permutation_length Hperm) as Hlength.
      assert (Hnextnd : NoDup next) by (eapply Permutation_NoDup; eauto).
      assert (Hnextin : In target next) by (eapply Permutation_in; eauto).
      pose proof (rr_round_credit _ _ _ _ _ Hnd Hin Hp Hstep) as Hcredit.
      assert (Hnextbudget : length next * (if Nat.eqb winner target then rest else S rest) +
        rr_rank target next <= fuel).
      { destruct (Nat.eqb winner target); simpl in *; nia. }
      destruct (IH (S clock) next (if Nat.eqb winner target then rest else S rest)
        Hnextnd Hnextin Hnextbudget) as [elapsed [final [Hrun [Hbound Hfinal]]]].
      exists (S elapsed),final. split.
      * cbn [rr_serve]. change (match rr_step pending order with
          | None => None
          | Some (w,q) => match rr_serve fuel others (S clock) target q
              (if Nat.eqb w target then rest else S rest) with
            | None => None | Some (e,f) => Some (S e,f) end end = Some (S elapsed,final)).
        rewrite Hstep, Hrun; reflexivity.
      * split; [lia|eapply Permutation_trans; eauto].
Qed.

(* No external service, FIFO or departure premise: this executable blocking
   request completes by the LR-shaped bound derived from the arbiter. *)
Theorem rr_request_completion others clock target order size :
  NoDup order -> In target order ->
  exists elapsed final,
    rr_serve (length order * size + length order - 1) others clock target order size =
      Some (elapsed,final) /\
    elapsed <= length order * size + length order - 1 /\ Permutation order final.
Proof.
  intros Hnd Hin. apply rr_serve_terminates; try assumption.
  pose proof (rr_rank_bound _ _ Hin). nia.
Qed.
Local Open Scope Q_scope.
Theorem rr_request_completion_lr others clock target order size :
  NoDup order -> In target order ->
  exists elapsed final,
    rr_serve (length order * size + length order - 1) others clock target order size =
      Some (elapsed,final) /\
    rr_qnat elapsed <= rr_qnat (length order - 1) +
      rr_qnat size / (1 / rr_qnat (length order)).
Proof.
  intros Hnd Hin.
  destruct (rr_request_completion others clock target order size Hnd Hin)
    as [elapsed [final [Hrun [Hbound Hperm]]]].
  exists elapsed,final; split; [exact Hrun|].
  pose proof (rr_rank_bound _ _ Hin) as Hrank.
  assert (HN : 0 < rr_qnat (length order)).
  { change (rr_qnat 0 < rr_qnat (length order)). unfold rr_qnat.
    rewrite <- Zlt_Qlt. apply Nat2Z.inj_lt; lia. }
  replace (length order * size + length order - 1)%nat
    with (length order - 1 + length order * size)%nat in Hbound by nia.
  apply rr_qnat_le in Hbound. rewrite rr_qnat_add, rr_qnat_mul in Hbound.
  setoid_replace (rr_qnat size / (1 / rr_qnat (length order)))
    with (rr_qnat (length order) * rr_qnat size) by (field; lra).
  exact Hbound.
Qed.
Print Assumptions rr_serve_terminates.
Print Assumptions rr_request_completion_lr.

Local Open Scope nat_scope.
Theorem rr_serve_tight_termination fuel others clock target order remaining :
  NoDup order -> In target order ->
  (match remaining with 0 => 0 | S rest => length order * rest + rr_rank target order + 1 end) <= fuel ->
  exists elapsed final, rr_serve fuel others clock target order remaining = Some (elapsed,final) /\
    elapsed <= fuel /\ Permutation order final.
Proof.
  revert clock order remaining. induction fuel as [|fuel IH]; intros clock order remaining Hnd Hin Hbudget.
  - destruct remaining as [|rest].
    + exists 0,order; repeat split; auto.
    + pose proof (rr_rank_bound _ _ Hin). simpl in Hbudget. nia.
  - destruct remaining as [|rest].
    + exists 0,order; repeat split; auto; lia.
    + set (pending := fun client => Nat.eqb client target || others clock client).
      assert (Hp : pending target = true) by (unfold pending; rewrite Nat.eqb_refl; reflexivity).
      destruct (rr_pending_progress pending order target Hin Hp) as [winner [next Hstep]].
      pose proof (rr_population_preserved _ _ _ _ Hstep) as Hperm.
      pose proof (Permutation_length Hperm) as Hlength.
      assert (Hnextnd : NoDup next) by (eapply Permutation_NoDup; eauto).
      assert (Hnextin : In target next) by (eapply Permutation_in; eauto).
      pose proof (rr_round_credit _ _ _ _ _ Hnd Hin Hp Hstep) as Hcredit.
      assert (Hnextbudget : (match (if Nat.eqb winner target then rest else S rest) with
          0 => 0 | S units => length next * units + rr_rank target next + 1 end) <= fuel).
      { destruct (Nat.eqb winner target); destruct rest; simpl in *; nia. }
      destruct (IH (S clock) next (if Nat.eqb winner target then rest else S rest)
        Hnextnd Hnextin Hnextbudget) as [elapsed [final [Hrun [Hbound Hfinal]]]].
      exists (S elapsed),final. split.
      * cbn [rr_serve]. change (match rr_step pending order with
          | None => None
          | Some (w,q) => match rr_serve fuel others (S clock) target q
              (if Nat.eqb w target then rest else S rest) with
            | None => None | Some (e,f) => Some (S e,f) end end = Some (S elapsed,final)).
        rewrite Hstep, Hrun; reflexivity.
      * split; [lia|eapply Permutation_trans; eauto].
Qed.

Theorem rr_request_tight_completion others clock target order size :
  NoDup order -> In target order ->
  exists elapsed final,
    rr_serve (length order * size) others clock target order size = Some (elapsed,final) /\
    elapsed <= length order * size /\ Permutation order final.
Proof.
  intros Hnd Hin. apply rr_serve_tight_termination; try assumption.
  pose proof (rr_rank_bound _ _ Hin). destruct size; simpl; nia.
Qed.
Print Assumptions rr_request_tight_completion.
