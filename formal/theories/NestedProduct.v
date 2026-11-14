(* SPDX-License-Identifier: BSD-3-Clause
   Symbolic polynomial accounting for a two-level reset loop. This is a
   proof-only counting model; assembly refinement is a separate obligation. *)
From Stdlib Require Import ZArith Bool Lia.
From WcetProof Require Import PotentialCount CountProgress.
Open Scope Z_scope.
Record nested_state := NestedState {
  nested_outer : Z;
  nested_inner : Z;
  nested_limit : Z;
  nested_body : bool
}.
Definition nested_wf s :=
  0 <= nested_outer s /\ 1 <= nested_limit s /\
  (nested_body s=true -> 1 <= nested_outer s /\ 0 <= nested_inner s <= nested_limit s).
Inductive nested_step : nested_state -> nested_state -> Prop :=
| NestedReset n i m : 0<n ->
    nested_step (NestedState n i m false) (NestedState n m m true)
| NestedTick n i m : 0<i ->
    nested_step (NestedState n i m true) (NestedState n (i-1) m true)
| NestedFinish n m :
    nested_step (NestedState n 0 m true) (NestedState (n-1) 0 m false).
Definition nested_charge s (_ : nested_state) :=
  if nested_body s && (0 <? nested_inner s) then 1 else 0.
Definition nested_polynomial s :=
  if nested_body s then (nested_outer s-1)*nested_limit s+nested_inner s
  else nested_outer s*nested_limit s.
Definition nested_terminal s := nested_body s=false /\ nested_outer s=0.
Definition nested_progress s := if nested_body s then
  if nested_inner s =? 0 then 2 else 0 else 1.
Definition nested_rank s := counted_progress_rank 2 (nested_polynomial s) (nested_progress s).
Lemma nested_preservation : count_invariant_closed nested_step nested_wf.
Proof. intros s t Hs Hstep; destruct Hstep; unfold nested_wf in *; cbn in *; intuition lia. Qed.
Lemma nested_nonnegative s : nested_wf s -> 0<=nested_polynomial s.
Proof.
  destruct s as [n i m body]; unfold nested_wf,nested_polynomial; cbn.
  destruct body; cbn; intros [Hn [Hm Hi]]; [specialize (Hi eq_refl)|]; nia.
Qed.
Lemma nested_accounting s t : nested_step s t ->
  nested_polynomial t+nested_charge s t=nested_polynomial s.
Proof.
  destruct 1; unfold nested_polynomial,nested_charge; cbn.
  - ring.
  - assert ((0 <? i)=true) by (apply Z.ltb_lt; assumption); rewrite H0; ring.
  - ring.
Qed.
Lemma nested_progress_bounds s : 0<=nested_progress s<=2.
Proof. unfold nested_progress; destruct (nested_body s); [destruct (nested_inner s =? 0)|]; lia. Qed.
Lemma nested_uncounted s t : nested_wf s -> nested_step s t -> nested_charge s t=0 ->
  nested_progress t<nested_progress s.
Proof.
  intros Hwf Hstep; destruct Hstep; unfold nested_charge,nested_progress,nested_wf in *; cbn in *.
  - intros _; destruct (m =? 0) eqn:E; [apply Z.eqb_eq in E; lia|lia].
  - assert ((0 <? i)=true) by (apply Z.ltb_lt; assumption); rewrite H0; discriminate.
  - intros _; lia.
Qed.
Lemma nested_rank_decreases s t : nested_wf s -> nested_step s t -> (nested_rank t<nested_rank s)%nat.
Proof.
  intros Hs Hstep; pose proof (nested_preservation _ _ Hs Hstep) as Ht.
  unfold nested_rank; eapply counted_progress_decreases with (charge:=nested_charge s t).
  - lia.
  - now apply nested_nonnegative.
  - now apply nested_nonnegative.
  - apply nested_progress_bounds.
  - apply nested_progress_bounds.
  - unfold nested_charge; destruct (nested_body s && (0 <? nested_inner s)); auto.
  - pose proof (nested_accounting _ _ Hstep); lia.
  - now apply nested_uncounted.
Qed.
Lemma nested_can_progress s : nested_wf s -> nested_terminal s \/ exists t, nested_step s t.
Proof.
  destruct s as [n i m body]; unfold nested_wf,nested_terminal; cbn.
  intros [Hn [Hm Hi]]; destruct body; cbn in *.
  - specialize (Hi eq_refl); right.
    destruct (Z.eq_dec i 0) as [->|Hne].
    + eexists; apply NestedFinish.
    + eexists; apply NestedTick; lia.
  - destruct (Z.eq_dec n 0) as [->|Hne]; [left; auto|right].
    eexists; apply NestedReset; lia.
Qed.
Lemma nested_terminal_no_step s : nested_terminal s -> ~ exists t,nested_step s t.
Proof. intros [Hb Hn] [t Hstep]; destruct Hstep; cbn in *; congruence || lia. Qed.
Lemma nested_path_accounting s t count length :
  counted_path nested_step nested_charge s t count length ->
  nested_polynomial t+count=nested_polynomial s.
Proof.
  intro H; induction H.
  - lia.
  - pose proof (nested_accounting _ _ H0); lia.
Qed.
Theorem nested_product_prefix n m incoming t count length :
  0<=n -> 1<=m ->
  counted_path nested_step nested_charge (NestedState n incoming m false) t count length ->
  0<=count<=n*m.
Proof.
  intros Hn Hm Hpath.
  eapply potential_prefix_bound with (increment:=nested_charge) (invariant:=nested_wf) (potential:=nested_polynomial)
    (s:=NestedState n incoming m false) (t:=t) (length:=length).
  - apply nested_preservation.
  - intros x y Hx Hxy; pose proof (nested_accounting _ _ Hxy); split; [unfold nested_charge; destruct (nested_body x && (0 <? nested_inner x)); lia|lia].
  - apply nested_nonnegative.
  - unfold nested_wf; cbn; intuition discriminate.
  - cbn; lia.
  - exact Hpath.
Qed.
Theorem nested_product_terminates n m incoming :
  0<=n -> 1<=m -> exists t count length,
  counted_path nested_step nested_charge (NestedState n incoming m false) t count length /\
  nested_terminal t /\ count=n*m.
Proof.
  intros Hn Hm.
  assert (Hi : nested_wf (NestedState n incoming m false)) by (unfold nested_wf; cbn; intuition discriminate).
  destruct (ranked_terminal_path nested_step nested_wf nested_terminal nested_rank
    nested_preservation nested_rank_decreases nested_can_progress nested_charge _ Hi)
    as [t [count [length [Hpath Hterm]]]].
  exists t,count,length; split; [exact Hpath|]; split; [exact Hterm|].
  pose proof (nested_path_accounting _ _ _ _ Hpath).
  destruct Hterm as [Hb Hz]; unfold nested_polynomial in *; cbn in *; rewrite Hb,Hz in H; nia.
Qed.
Theorem nested_product_no_infinite n m incoming run :
  0<=n -> 1<=m -> run 0%nat=NestedState n incoming m false ->
  ~ (forall k,nested_step (run k) (run (S k))).
Proof.
  intros Hn Hm Hi; eapply ranked_no_infinite with (invariant:=nested_wf) (rank:=nested_rank).
  - apply nested_preservation.
  - apply nested_rank_decreases.
  - rewrite Hi; unfold nested_wf; cbn; intuition discriminate.
Qed.
Theorem nested_product_maximal_finite n m incoming t count length :
  0<=n -> 1<=m ->
  counted_path nested_step nested_charge (NestedState n incoming m false) t count length ->
  (~ exists u, nested_step t u) -> nested_terminal t /\ count=n*m.
Proof.
  intros Hn Hm Hpath Hdead.
  assert (Hi : nested_wf (NestedState n incoming m false)) by (unfold nested_wf; cbn; intuition discriminate).
  assert (Ht : nested_wf t) by (eapply counted_path_invariant; [exact nested_preservation|exact Hpath|exact Hi]).
  destruct (nested_can_progress t Ht) as [Hterm|Hnext]; [|contradiction].
  split; [exact Hterm|]. pose proof (nested_path_accounting _ _ _ _ Hpath).
  destruct Hterm as [Hb Hz]; unfold nested_polynomial in *; cbn in *; rewrite Hb,Hz in H; nia.
Qed.
