(* SPDX-License-Identifier: BSD-3-Clause
   Ordering instance of existing count/progress and well-foundedness proofs. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderInvariant
  AssemblyOrderPotential AssemblyOrderProgress AssemblyPotentialBase AssemblyAffineForm AssemblyAffinePotential
  PotentialCount CountProgress AssemblyLocationEffects AssemblyLocationPotential.
Import ListNotations.
Open Scope Z_scope.
Definition location_total_check program exit initial rows sites forms offsets upper ranks cap :=
  location_potential_check program exit initial rows sites forms offsets upper &&
  order_progress_check program exit rows sites ranks cap.
Definition location_total_rank forms offsets ranks cap s :=
  counted_progress_rank cap (location_potential forms offsets s)
    (potential_offset ranks (order_pc s)).

Lemma location_total_initial program exit initial rows sites forms offsets upper ranks cap s :
  location_total_check program exit initial rows sites forms offsets upper ranks cap = true ->
  order_gamma initial s -> orders_gamma rows s.
Proof.
  unfold location_total_check; rewrite andb_true_iff; intros [Hc _] Hs.
  apply location_checked_values in Hc; unfold order_check in Hc.
  apply andb_true_iff in Hc as [Hinit _]; eapply order_covered_sound; eauto.
Qed.
Lemma location_total_closed program exit initial rows sites forms offsets upper ranks cap :
  location_total_check program exit initial rows sites forms offsets upper ranks cap = true ->
  count_invariant_closed (order_step program) (orders_gamma rows).
Proof.
  unfold location_total_check; rewrite andb_true_iff; intros [Hc _] s t Hs Hstep.
  eapply order_check_closed; [eapply location_checked_values; exact Hc|exact Hs|exact Hstep].
Qed.
Theorem location_total_rank_decreases program exit initial rows sites forms offsets upper ranks cap s t :
  location_total_check program exit initial rows sites forms offsets upper ranks cap = true ->
  orders_gamma rows s -> order_step program s t ->
  (location_total_rank forms offsets ranks cap t < location_total_rank forms offsets ranks cap s)%nat.
Proof.
  intros Hcheck Hs Hstep.
  pose proof (location_total_closed _ _ _ _ _ _ _ _ _ _ Hcheck _ _ Hs Hstep) as Ht.
  unfold location_total_check in Hcheck; apply andb_true_iff in Hcheck as [Hc Hp].
  unfold location_total_rank; eapply counted_progress_decreases with (charge:=order_increment sites s t).
  - eapply order_progress_cap; eauto.
  - eapply location_potential_nonnegative; eauto.
  - eapply location_potential_nonnegative; eauto.
  - eapply order_progress_bounds; eauto.
  - eapply order_progress_bounds; eauto.
  - unfold order_increment,potential_charge; destruct (existsb (Z.eqb (order_pc s)) sites); auto.
  - eapply location_potential_local; eauto.
  - eapply order_progress_uncounted; eauto.
Qed.

Theorem location_total_terminal_iff program exit initial rows sites forms offsets upper ranks cap s :
  location_total_check program exit initial rows sites forms offsets upper ranks cap = true ->
  orders_gamma rows s -> (order_pc s = exit <-> order_next program s = None).
Proof.
  unfold location_total_check; rewrite andb_true_iff; intros [Hc Hp] Hs; split.
  - intro He; unfold order_next; rewrite He, (order_progress_exit _ _ _ _ _ _ Hp); reflexivity.
  - intro Hnone; destruct (order_check_progress _ _ _ _ _ (location_checked_values _ _ _ _ _ _ _ _ Hc) Hs)
      as [He|[t Hstep]]; [exact He|].
    unfold order_step in Hstep; rewrite Hnone in Hstep; discriminate.
Qed.

Theorem location_total_terminates program exit initial rows sites forms offsets upper ranks cap s :
  location_total_check program exit initial rows sites forms offsets upper ranks cap = true ->
  order_gamma initial s -> exists t count length,
    counted_path (order_step program) (order_increment sites) s t count length /\
    order_pc t = exit /\ order_next program t = None /\ 0 <= count <= upper.
Proof.
  intros Hcheck Hi.
  assert (Hclosed := location_total_closed _ _ _ _ _ _ _ _ _ _ Hcheck).
  assert (Hinitial := location_total_initial _ _ _ _ _ _ _ _ _ _ _ Hcheck Hi).
  pose proof (location_total_rank_decreases program exit initial rows sites forms offsets upper ranks cap) as Hdecreases.
  assert (Hvalues : order_check program exit initial rows = true).
  { unfold location_total_check in Hcheck; apply andb_true_iff in Hcheck as [Hc _].
    eapply location_checked_values; exact Hc. }
  destruct (ranked_terminal_path (order_step program) (orders_gamma rows) (fun t => order_pc t=exit)
    (location_total_rank forms offsets ranks cap) Hclosed (fun x y => Hdecreases x y Hcheck)
    (fun x => order_check_progress _ _ _ _ x Hvalues) (order_increment sites) s Hinitial)
    as [t [count [length [Hpath Hexit]]]].
  exists t,count,length; split; [exact Hpath|]; split; [exact Hexit|]; split.
  - apply (location_total_terminal_iff _ _ _ _ _ _ _ _ _ _ _ Hcheck).
    + eapply counted_path_invariant; eauto.
    + exact Hexit.
  - unfold location_total_check in Hcheck; apply andb_true_iff in Hcheck as [Hc _].
    eapply location_potential_prefix_bound; eauto.
Qed.

Theorem location_total_no_infinite program exit initial rows sites forms offsets upper ranks cap run :
  location_total_check program exit initial rows sites forms offsets upper ranks cap = true ->
  order_gamma initial (run 0%nat) ->
  ~ (forall n, order_step program (run n) (run (S n))).
Proof.
  intros Hcheck Hi.
  eapply ranked_no_infinite with (invariant:=orders_gamma rows) (rank:=location_total_rank forms offsets ranks cap).
  - eapply location_total_closed; exact Hcheck.
  - intros s t Hs Ht; eapply location_total_rank_decreases; eauto.
  - eapply location_total_initial; eauto.
Qed.

Theorem location_total_maximal_finite program exit initial rows sites forms offsets upper ranks cap s t count length :
  location_total_check program exit initial rows sites forms offsets upper ranks cap = true ->
  order_gamma initial s ->
  counted_path (order_step program) (order_increment sites) s t count length ->
  order_next program t = None -> order_pc t = exit /\ 0 <= count <= upper.
Proof.
  intros Hcheck Hi Hpath Hnone; split.
  - apply (location_total_terminal_iff _ _ _ _ _ _ _ _ _ _ _ Hcheck); [|exact Hnone].
    eapply counted_path_invariant; [eapply location_total_closed; exact Hcheck|exact Hpath|].
    eapply location_total_initial; eauto.
  - unfold location_total_check in Hcheck; apply andb_true_iff in Hcheck as [Hc _].
    eapply location_potential_prefix_bound; eauto.
Qed.

(* A bound on architectural instruction steps, not cycles or WCET. It follows
   from the combined rank, rather than any per-instruction timing constant. *)
Theorem location_total_prefix_length program exit initial rows sites forms offsets upper ranks cap s t count length :
  location_total_check program exit initial rows sites forms offsets upper ranks cap = true ->
  order_gamma initial s ->
  counted_path (order_step program) (order_increment sites) s t count length ->
  (length <= Z.to_nat ((cap+1)*upper+cap))%nat.
Proof.
  intros Hcheck Hi Hpath.
  pose proof (location_total_initial _ _ _ _ _ _ _ _ _ _ _ Hcheck Hi) as Hinitial.
  assert (Hlen : (location_total_rank forms offsets ranks cap t + length <=
    location_total_rank forms offsets ranks cap s)%nat).
  { eapply ranked_prefix_length; [eapply location_total_closed; exact Hcheck| |exact Hpath|exact Hinitial].
    intros x y Hx Hxy; eapply location_total_rank_decreases; eauto. }
  unfold location_total_check in Hcheck; apply andb_true_iff in Hcheck as [Hc Hp].
  pose proof (order_progress_cap _ _ _ _ _ _ Hp) as Hcap.
  pose proof (order_progress_bounds _ _ _ _ _ _ _ Hp Hinitial) as Hrank.
  pose proof (location_potential_nonnegative _ _ _ _ _ _ _ _ _ Hc Hinitial) as Hnonneg.
  assert (Hu : location_potential forms offsets s <= upper).
  { eapply location_checked_initial_upper; eauto. }
  assert (Hupper : (location_total_rank forms offsets ranks cap s <=
    Z.to_nat ((cap+1)*upper+cap))%nat).
  { unfold location_total_rank, counted_progress_rank; apply Z2Nat.inj_le; nia. }
  lia.
Qed.

Record location_total_evidence := LocationTotalEvidence {
  location_total_rows : list order_value;
  location_total_witness : location_witness;
  location_total_ranks : list (Z*Z);
  location_total_cap : Z
}.
Definition location_total_evidence_check program exit initial sites evidence :=
  let w := location_total_witness evidence in
  location_total_check program exit initial (location_total_rows evidence) sites
    (location_witness_forms w) (location_witness_offsets w)
    (location_witness_upper w) (location_total_ranks evidence) (location_total_cap evidence).
