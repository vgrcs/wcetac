(* SPDX-License-Identifier: BSD-3-Clause
   Ordering instance of existing count/progress and well-foundedness proofs. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderInvariant
  AssemblyOrderPotential AssemblyOrderProgress AssemblyPotentialBase AssemblyAffineForm AssemblyAffinePotential
  PotentialCount CountProgress AssemblyPolynomial AssemblyPolynomialPotential AssemblyPolynomialCertificate.
Import ListNotations.
Open Scope Z_scope.
Definition relational_total_check program exit initial rows sites forms upper ranks cap :=
  relational_certificate program exit initial rows sites forms upper /\
  order_progress_check program exit rows sites ranks cap=true.
Definition relational_total_rank forms ranks cap s :=
  counted_progress_rank cap (polynomial_potential forms s)
    (potential_offset ranks (order_pc s)).

Lemma relational_total_initial program exit initial rows sites forms upper ranks cap s :
  relational_total_check program exit initial rows sites forms upper ranks cap ->
  order_gamma initial s -> orders_gamma rows s.
Proof.
  unfold relational_total_check; intros [Hc _] Hs.
  apply relational_values in Hc; unfold order_check in Hc.
  apply andb_true_iff in Hc as [Hinit _]; eapply order_covered_sound; eauto.
Qed.
Lemma relational_total_closed program exit initial rows sites forms upper ranks cap :
  relational_total_check program exit initial rows sites forms upper ranks cap ->
  count_invariant_closed (order_step program) (orders_gamma rows).
Proof.
  unfold relational_total_check; intros [Hc _] s t Hs Hstep.
  eapply order_check_closed; [eapply relational_values; exact Hc|exact Hs|exact Hstep].
Qed.
Theorem relational_total_rank_decreases program exit initial rows sites forms upper ranks cap s t :
  relational_total_check program exit initial rows sites forms upper ranks cap ->
  orders_gamma rows s -> order_step program s t ->
  (relational_total_rank forms ranks cap t < relational_total_rank forms ranks cap s)%nat.
Proof.
  intros Hcheck Hs Hstep.
  pose proof (relational_total_closed _ _ _ _ _ _ _ _ _ Hcheck _ _ Hs Hstep) as Ht.
  unfold relational_total_check in Hcheck; destruct Hcheck as [Hc Hp].
  unfold relational_total_rank; eapply counted_progress_decreases with (charge:=order_increment sites s t).
  - eapply order_progress_cap; eauto.
  - eapply relational_nonnegative; eauto.
  - eapply relational_nonnegative; eauto.
  - eapply order_progress_bounds; eauto.
  - eapply order_progress_bounds; eauto.
  - unfold order_increment,potential_charge; destruct (existsb (Z.eqb (order_pc s)) sites); auto.
  - eapply relational_local; eauto.
  - eapply order_progress_uncounted; eauto.
Qed.

Theorem relational_total_terminal_iff program exit initial rows sites forms upper ranks cap s :
  relational_total_check program exit initial rows sites forms upper ranks cap ->
  orders_gamma rows s -> (order_pc s = exit <-> order_next program s = None).
Proof.
  unfold relational_total_check; intros [Hc Hp] Hs; split.
  - intro He; unfold order_next; rewrite He, (order_progress_exit _ _ _ _ _ _ Hp); reflexivity.
  - intro Hnone; destruct (order_check_progress _ _ _ _ _ (relational_values _ _ _ _ _ _ _ Hc) Hs)
      as [He|[t Hstep]]; [exact He|].
    unfold order_step in Hstep; rewrite Hnone in Hstep; discriminate.
Qed.

Theorem relational_total_terminates program exit initial rows sites forms upper ranks cap s :
  relational_total_check program exit initial rows sites forms upper ranks cap ->
  order_gamma initial s -> exists t count length,
    counted_path (order_step program) (order_increment sites) s t count length /\
    order_pc t = exit /\ order_next program t = None /\ 0 <= count <= upper.
Proof.
  intros Hcheck Hi.
  assert (Hclosed := relational_total_closed _ _ _ _ _ _ _ _ _ Hcheck).
  assert (Hinitial := relational_total_initial _ _ _ _ _ _ _ _ _ _ Hcheck Hi).
  pose proof (relational_total_rank_decreases program exit initial rows sites forms upper ranks cap) as Hdecreases.
  assert (Hvalues : order_check program exit initial rows = true).
  { unfold relational_total_check in Hcheck; destruct Hcheck as [Hc _].
    eapply relational_values; exact Hc. }
  destruct (ranked_terminal_path (order_step program) (orders_gamma rows) (fun t => order_pc t=exit)
    (relational_total_rank forms ranks cap) Hclosed (fun x y => Hdecreases x y Hcheck)
    (fun x => order_check_progress _ _ _ _ x Hvalues) (order_increment sites) s Hinitial)
    as [t [count [length [Hpath Hexit]]]].
  exists t,count,length; split; [exact Hpath|]; split; [exact Hexit|]; split.
  - apply (relational_total_terminal_iff _ _ _ _ _ _ _ _ _ _ Hcheck).
    + eapply counted_path_invariant; eauto.
    + exact Hexit.
  - unfold relational_total_check in Hcheck; destruct Hcheck as [Hc _].
    eapply relational_prefix_bound; eauto.
Qed.

Theorem relational_total_no_infinite program exit initial rows sites forms upper ranks cap run :
  relational_total_check program exit initial rows sites forms upper ranks cap ->
  order_gamma initial (run 0%nat) ->
  ~ (forall n, order_step program (run n) (run (S n))).
Proof.
  intros Hcheck Hi.
  eapply ranked_no_infinite with (invariant:=orders_gamma rows) (rank:=relational_total_rank forms ranks cap).
  - eapply relational_total_closed; exact Hcheck.
  - intros s t Hs Ht; eapply relational_total_rank_decreases; eauto.
  - eapply relational_total_initial; eauto.
Qed.

Theorem relational_total_maximal_finite program exit initial rows sites forms upper ranks cap s t count length :
  relational_total_check program exit initial rows sites forms upper ranks cap ->
  order_gamma initial s ->
  counted_path (order_step program) (order_increment sites) s t count length ->
  order_next program t = None -> order_pc t = exit /\ 0 <= count <= upper.
Proof.
  intros Hcheck Hi Hpath Hnone; split.
  - apply (relational_total_terminal_iff _ _ _ _ _ _ _ _ _ _ Hcheck); [|exact Hnone].
    eapply counted_path_invariant; [eapply relational_total_closed; exact Hcheck|exact Hpath|].
    eapply relational_total_initial; eauto.
  - unfold relational_total_check in Hcheck; destruct Hcheck as [Hc _].
    eapply relational_prefix_bound; eauto.
Qed.

(* A bound on architectural instruction steps, not cycles or WCET. It follows
   from the combined rank, rather than any per-instruction timing constant. *)
Theorem relational_total_prefix_length program exit initial rows sites forms upper ranks cap s t count length :
  relational_total_check program exit initial rows sites forms upper ranks cap ->
  order_gamma initial s ->
  counted_path (order_step program) (order_increment sites) s t count length ->
  (length <= Z.to_nat ((cap+1)*upper+cap))%nat.
Proof.
  intros Hcheck Hi Hpath.
  pose proof (relational_total_initial _ _ _ _ _ _ _ _ _ _ Hcheck Hi) as Hinitial.
  assert (Hlen : (relational_total_rank forms ranks cap t + length <=
    relational_total_rank forms ranks cap s)%nat).
  { eapply ranked_prefix_length; [eapply relational_total_closed; exact Hcheck| |exact Hpath|exact Hinitial].
    intros x y Hx Hxy; eapply relational_total_rank_decreases; eauto. }
  unfold relational_total_check in Hcheck; destruct Hcheck as [Hc Hp].
  pose proof (order_progress_cap _ _ _ _ _ _ Hp) as Hcap.
  pose proof (order_progress_bounds _ _ _ _ _ _ _ Hp Hinitial) as Hrank.
  pose proof (relational_nonnegative _ _ _ _ _ _ _ _ Hc Hinitial) as Hnonneg.
  assert (Hu : polynomial_potential forms s <= upper).
  { eapply relational_initial_upper; eauto. }
  assert (Hupper : (relational_total_rank forms ranks cap s <=
    Z.to_nat ((cap+1)*upper+cap))%nat).
  { unfold relational_total_rank, counted_progress_rank; apply Z2Nat.inj_le; nia. }
  lia.
Qed.
