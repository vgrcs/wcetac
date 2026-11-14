(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Independent adaptation of the local CFG annotation argument in Pastis,
   Carbonneaux et al., CAV 2017, sections 2/4/8 and CFG.v:PA_VC/ia_sound
   (artifact caf9914e9eee59e8294d6b81c100ac4122e52381).
   Generalized to an arbitrary transition relation, with a separate invariant
   premise and explicit nonnegative traversal increments. No upstream source
   is imported, no integer-program semantics is substituted for machine words.
   Proof-object validation: these are local obligations in Prop, NOT an
   executable inference algorithm or a new certificate byte format. *)
From Stdlib Require Import ZArith Lia.
Open Scope Z_scope.

Section Potential.
  Context {State : Type} (step : State -> State -> Prop).
  Variable increment : State -> State -> Z.

  Inductive counted_path : State -> State -> Z -> nat -> Prop :=
  | CountedRefl s : counted_path s s 0 0
  | CountedNext s t u count length :
      counted_path s t count length -> step t u ->
      counted_path s u (count + increment t u) (S length).

  Variable invariant : State -> Prop.
  Definition count_invariant_closed :=
    forall s t, invariant s -> step s t -> invariant t.

  Lemma counted_path_invariant : count_invariant_closed ->
    forall s t count length, counted_path s t count length ->
    invariant s -> invariant t.
  Proof. intros H s t c n Hp; induction Hp; eauto. Qed.

  Variable potential : State -> Z.
  Definition potential_local := forall s t,
    invariant s -> step s t ->
    0 <= increment s t /\ potential t + increment s t <= potential s.

  Theorem potential_prefix_accounting : count_invariant_closed -> potential_local ->
    forall s t count length, counted_path s t count length -> invariant s ->
    invariant t /\ 0 <= count /\ count + potential t <= potential s.
  Proof.
    intros Hclosed Hlocal s t c n Hp; induction Hp; intro Hinit.
    - repeat split; auto; lia.
    - destruct (IHHp Hinit) as [Ht [Hc Hbound]].
      destruct (Hlocal _ _ Ht H) as [Hinc Hpay].
      split; [eapply Hclosed; eauto|]; split; lia.
  Qed.

  Theorem potential_prefix_bound : count_invariant_closed -> potential_local ->
    (forall s, invariant s -> 0 <= potential s) ->
    forall s t count length upper,
      invariant s -> potential s <= upper -> counted_path s t count length ->
      0 <= count <= upper.
  Proof.
    intros Hclosed Hlocal Hnonneg s t c n U Hinit Hupper Hp.
    destruct (potential_prefix_accounting Hclosed Hlocal _ _ _ _ Hp Hinit)
      as [Ht [Hc Hbound]]. specialize (Hnonneg _ Ht); lia.
  Qed.

  (* Equality is optional: useful for exact countdown counts, never required
     by the upper-bound theorem. *)
  Theorem potential_prefix_exact : count_invariant_closed ->
    (forall s t, invariant s -> step s t ->
      potential t + increment s t = potential s) ->
    forall s t count length, counted_path s t count length -> invariant s ->
      count + potential t = potential s.
  Proof.
    intros Hclosed Hexact s t c n Hp; induction Hp; intro Hinit; [lia|].
    pose proof (counted_path_invariant Hclosed _ _ _ _ Hp Hinit) as Ht.
    specialize (IHHp Hinit); specialize (Hexact _ _ Ht H); lia.
  Qed.
End Potential.

Arguments CountedRefl {State step increment} s.
Arguments CountedNext {State step increment s t u count length} _ _.

(* Independent progress obligation. A finite bound on selected traversals does
   not itself rule out infinite zero-increment paths or nonterminal deadlocks. *)
Section Progress.
  Context {State : Type} (step : State -> State -> Prop).
  Variable invariant terminal : State -> Prop.
  Variable rank : State -> nat.
  Hypothesis closed : forall s t, invariant s -> step s t -> invariant t.
  Hypothesis decreases : forall s t, invariant s -> step s t -> (rank t < rank s)%nat.
  Hypothesis progress : forall s, invariant s -> terminal s \/ exists t, step s t.

  Theorem ranked_terminal_path (increment : State -> State -> Z) :
    forall s, invariant s -> exists t count length,
      counted_path step increment s t count length /\ terminal t.
  Proof.
    assert (H : forall n s, rank s = n -> invariant s -> exists t c k,
      counted_path step increment s t c k /\ terminal t).
    { intro n; induction n using lt_wf_ind; intros s Hr Hi.
      destruct (progress _ Hi) as [Ht|[u Hu]].
      - exists s, 0, 0%nat; split; [constructor|assumption].
      - destruct (H (rank u) ltac:(specialize (decreases _ _ Hi Hu); lia)
          u eq_refl (closed _ _ Hi Hu)) as [t [c [k [Hp Ht]]]].
        assert (Hprepend : forall a b c k, counted_path step increment a b c k ->
          step s a -> exists c' k', counted_path step increment s b c' k').
        { intros a b cost len Hpath; induction Hpath; intro Hsa.
          - eexists; eexists; eapply CountedNext; [constructor|exact Hsa].
          - destruct (IHHpath Hsa) as [c' [k' Hprefix]].
            eexists; eexists; eapply CountedNext; eauto. }
        destruct (Hprepend _ _ _ _ Hp Hu) as [c' [k' Hprefix]].
        exists t,c',k'; auto. }
    intros s Hi; eapply H; eauto.
  Qed.

  Theorem ranked_no_infinite : forall run : nat -> State,
    invariant (run 0%nat) -> ~ (forall n, step (run n) (run (S n))).
  Proof.
    intros run Hi Hrun.
    assert (Hprefix : forall n, invariant (run n) /\
      (rank (run n) + n <= rank (run 0%nat))%nat).
    { intro n; induction n; [split; auto; lia|].
      destruct IHn as [Hin Hr]. split; [eapply closed; eauto|].
      pose proof (decreases _ _ Hin (Hrun n)); lia. }
    destruct (Hprefix (S (rank (run 0%nat)))); lia.
  Qed.
End Progress.
