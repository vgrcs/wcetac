(* SPDX-License-Identifier: BSD-3-Clause
   Affine counts composed with the existing independent progress checker. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics
  AssemblyValues AssemblyValueAnalysis PotentialCount AssemblyPotential CountProgress
  AssemblyProgress AssemblyAffineForm AssemblyAffinePotential.
Import ListNotations.
Open Scope Z_scope.
Definition affine_total_check program exit initial rows sites terms offsets upper ranks cap :=
  affine_check program exit initial rows sites terms offsets upper &&
  progress_check program exit rows sites ranks cap.
Definition affine_total_rank terms offsets ranks cap s :=
  counted_progress_rank cap (affine_potential terms offsets s)
    (potential_offset ranks (loop_pc s)).

Lemma affine_total_initial program exit initial rows sites terms offsets upper ranks cap s :
  affine_total_check program exit initial rows sites terms offsets upper ranks cap = true ->
  value_gamma initial s -> values_gamma rows s.
Proof.
  unfold affine_total_check; rewrite andb_true_iff; intros [Hc _] Hs.
  apply affine_checked_values in Hc; unfold value_check in Hc.
  apply andb_true_iff in Hc as [Hinit _]; eapply value_covered_sound; eauto.
Qed.
Lemma affine_total_closed program exit initial rows sites terms offsets upper ranks cap :
  affine_total_check program exit initial rows sites terms offsets upper ranks cap = true ->
  count_invariant_closed (loop_step program) (values_gamma rows).
Proof.
  unfold affine_total_check; rewrite andb_true_iff; intros [Hc _] s t Hs Hstep.
  eapply value_check_closed; [eapply affine_checked_values; exact Hc|exact Hs|exact Hstep].
Qed.
Theorem affine_total_rank_decreases program exit initial rows sites terms offsets upper ranks cap s t :
  affine_total_check program exit initial rows sites terms offsets upper ranks cap = true ->
  values_gamma rows s -> loop_step program s t ->
  (affine_total_rank terms offsets ranks cap t < affine_total_rank terms offsets ranks cap s)%nat.
Proof.
  intros Hcheck Hs Hstep.
  pose proof (affine_total_closed _ _ _ _ _ _ _ _ _ _ Hcheck _ _ Hs Hstep) as Ht.
  unfold affine_total_check in Hcheck; apply andb_true_iff in Hcheck as [Hc Hp].
  unfold affine_total_rank; eapply counted_progress_decreases with (charge:=potential_increment sites s t).
  - eapply progress_checked_cap; eauto.
  - eapply affine_checked_nonnegative; eauto.
  - eapply affine_checked_nonnegative; eauto.
  - eapply progress_checked_bounds; eauto.
  - eapply progress_checked_bounds; eauto.
  - unfold potential_increment; destruct (existsb (Z.eqb (loop_pc s)) sites); auto.
  - eapply affine_checked_local; eauto.
  - eapply progress_checked_uncounted; eauto.
Qed.

Theorem affine_total_terminal_iff program exit initial rows sites terms offsets upper ranks cap s :
  affine_total_check program exit initial rows sites terms offsets upper ranks cap = true ->
  values_gamma rows s -> (loop_pc s = exit <-> loop_next program s = None).
Proof.
  unfold affine_total_check; rewrite andb_true_iff; intros [Hc Hp] Hs; split.
  - intro He; unfold loop_next; rewrite He, (progress_checked_exit _ _ _ _ _ _ Hp); reflexivity.
  - intro Hnone; destruct (value_check_progress _ _ _ _ _ (affine_checked_values _ _ _ _ _ _ _ _ Hc) Hs)
      as [He|[t Hstep]]; [exact He|].
    unfold loop_step in Hstep; rewrite Hnone in Hstep; discriminate.
Qed.

Theorem affine_total_terminates program exit initial rows sites terms offsets upper ranks cap s :
  affine_total_check program exit initial rows sites terms offsets upper ranks cap = true ->
  value_gamma initial s -> exists t count length,
    counted_path (loop_step program) (potential_increment sites) s t count length /\
    loop_pc t = exit /\ loop_next program t = None /\ 0 <= count <= upper.
Proof.
  intros Hcheck Hi.
  assert (Hclosed := affine_total_closed _ _ _ _ _ _ _ _ _ _ Hcheck).
  assert (Hinitial := affine_total_initial _ _ _ _ _ _ _ _ _ _ _ Hcheck Hi).
  pose proof (affine_total_rank_decreases program exit initial rows sites terms offsets upper ranks cap) as Hdecreases.
  assert (Hvalues : value_check program exit initial rows = true).
  { unfold affine_total_check in Hcheck; apply andb_true_iff in Hcheck as [Hc _].
    eapply affine_checked_values; exact Hc. }
  destruct (ranked_terminal_path (loop_step program) (values_gamma rows) (fun t => loop_pc t=exit)
    (affine_total_rank terms offsets ranks cap) Hclosed (fun x y => Hdecreases x y Hcheck)
    (fun x => value_check_progress _ _ _ _ x Hvalues) (potential_increment sites) s Hinitial)
    as [t [count [length [Hpath Hexit]]]].
  exists t,count,length; split; [exact Hpath|]; split; [exact Hexit|]; split.
  - apply (affine_total_terminal_iff _ _ _ _ _ _ _ _ _ _ _ Hcheck).
    + eapply counted_path_invariant; eauto.
    + exact Hexit.
  - unfold affine_total_check in Hcheck; apply andb_true_iff in Hcheck as [Hc _].
    eapply affine_check_prefix_bound; eauto.
Qed.

Theorem affine_total_no_infinite program exit initial rows sites terms offsets upper ranks cap run :
  affine_total_check program exit initial rows sites terms offsets upper ranks cap = true ->
  value_gamma initial (run 0%nat) ->
  ~ (forall n, loop_step program (run n) (run (S n))).
Proof.
  intros Hcheck Hi.
  eapply ranked_no_infinite with (invariant:=values_gamma rows) (rank:=affine_total_rank terms offsets ranks cap).
  - eapply affine_total_closed; exact Hcheck.
  - intros s t Hs Ht; eapply affine_total_rank_decreases; eauto.
  - eapply affine_total_initial; eauto.
Qed.

Theorem affine_total_maximal_finite program exit initial rows sites terms offsets upper ranks cap s t count length :
  affine_total_check program exit initial rows sites terms offsets upper ranks cap = true ->
  value_gamma initial s ->
  counted_path (loop_step program) (potential_increment sites) s t count length ->
  loop_next program t = None -> loop_pc t = exit /\ 0 <= count <= upper.
Proof.
  intros Hcheck Hi Hpath Hnone; split.
  - apply (affine_total_terminal_iff _ _ _ _ _ _ _ _ _ _ _ Hcheck); [|exact Hnone].
    eapply counted_path_invariant; [eapply affine_total_closed; exact Hcheck|exact Hpath|].
    eapply affine_total_initial; eauto.
  - unfold affine_total_check in Hcheck; apply andb_true_iff in Hcheck as [Hc _].
    eapply affine_check_prefix_bound; eauto.
Qed.

(* A bound on architectural instruction steps, not cycles or WCET. It follows
   from the combined rank, rather than any per-instruction timing constant. *)
Theorem affine_total_prefix_length program exit initial rows sites terms offsets upper ranks cap s t count length :
  affine_total_check program exit initial rows sites terms offsets upper ranks cap = true ->
  value_gamma initial s ->
  counted_path (loop_step program) (potential_increment sites) s t count length ->
  (length <= Z.to_nat ((cap+1)*upper+cap))%nat.
Proof.
  intros Hcheck Hi Hpath.
  pose proof (affine_total_initial _ _ _ _ _ _ _ _ _ _ _ Hcheck Hi) as Hinitial.
  assert (Hlen : (affine_total_rank terms offsets ranks cap t + length <=
    affine_total_rank terms offsets ranks cap s)%nat).
  { eapply ranked_prefix_length; [eapply affine_total_closed; exact Hcheck| |exact Hpath|exact Hinitial].
    intros x y Hx Hxy; eapply affine_total_rank_decreases; eauto. }
  unfold affine_total_check in Hcheck; apply andb_true_iff in Hcheck as [Hc Hp].
  pose proof (progress_checked_cap _ _ _ _ _ _ Hp) as Hcap.
  pose proof (progress_checked_bounds _ _ _ _ _ _ _ Hp Hinitial) as Hrank.
  pose proof (affine_checked_nonnegative _ _ _ _ _ _ _ _ _ Hc Hinitial) as Hnonneg.
  assert (Hu : affine_potential terms offsets s <= upper).
  { eapply affine_checked_initial_upper; eauto. }
  assert (Hupper : (affine_total_rank terms offsets ranks cap s <=
    Z.to_nat ((cap+1)*upper+cap))%nat).
  { unfold affine_total_rank, counted_progress_rank; apply Z2Nat.inj_le; nia. }
  lia.
Qed.

Record affine_total_evidence := AffineTotalEvidence {
  affine_total_rows : list value_state;
  affine_total_witness : affine_witness;
  affine_total_ranks : list (Z*Z);
  affine_total_cap : Z
}.
Definition affine_total_evidence_check program exit initial sites evidence :=
  let w := affine_total_witness evidence in
  affine_total_check program exit initial (affine_total_rows evidence) sites
    (affine_normalize (affine_witness_terms w)) (affine_witness_offsets w)
    (affine_witness_upper w) (affine_total_ranks evidence) (affine_total_cap evidence).
