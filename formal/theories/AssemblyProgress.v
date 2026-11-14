(* SPDX-License-Identifier: BSD-3-Clause
   Immutable progress evidence, separate from values and count potentials.
   Uncounted successors strictly decrease a bounded static-PC rank.
   A declared exit must actually have no instruction. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics
  AssemblyValues AssemblyValueAnalysis PotentialCount AssemblyPotential CountProgress AssemblyAffinePotential.
Import ListNotations.
Open Scope Z_scope.

Definition progress_check_row program sites ranks cap a :=
  (0 <=? potential_offset ranks (value_pc a)) &&
  (potential_offset ranks (value_pc a) <=? cap) &&
  if existsb (Z.eqb (value_pc a)) sites then true else
  match program (value_pc a) with
  | None => true
  | Some _ => match value_successors program a with
    | None => false
    | Some outputs => forallb (fun b =>
        potential_offset ranks (value_pc b) <? potential_offset ranks (value_pc a)) outputs
    end end.
Definition progress_check program exit rows sites ranks cap :=
  (0 <=? cap) && (match program exit with None => true | Some _ => false end) &&
  forallb (progress_check_row program sites ranks cap) rows.
Definition assembly_total_check program exit initial rows sites r offsets upper ranks cap :=
  potential_check program exit initial rows sites r offsets upper &&
  progress_check program exit rows sites ranks cap.
Definition assembly_total_rank r offsets ranks cap s :=
  counted_progress_rank cap (assembly_potential r offsets s)
    (potential_offset ranks (loop_pc s)).

Lemma progress_checked_cap program exit rows sites ranks cap :
  progress_check program exit rows sites ranks cap = true -> 0 <= cap.
Proof. unfold progress_check; repeat rewrite andb_true_iff; intros [[H _] _]; now apply Z.leb_le in H. Qed.
Lemma progress_checked_exit program exit rows sites ranks cap :
  progress_check program exit rows sites ranks cap = true -> program exit = None.
Proof.
  unfold progress_check; repeat rewrite andb_true_iff; intros [[_ H] _].
  destruct (program exit); [discriminate|reflexivity].
Qed.
Lemma progress_checked_bounds program exit rows sites ranks cap s :
  progress_check program exit rows sites ranks cap = true -> values_gamma rows s ->
  0 <= potential_offset ranks (loop_pc s) <= cap.
Proof.
  unfold progress_check; repeat rewrite andb_true_iff; intros [_ Hrows] [a [Ha [Hp _]]].
  apply forallb_forall with (x:=a) in Hrows; [|exact Ha].
  unfold progress_check_row in Hrows; apply andb_true_iff in Hrows as [H _].
  apply andb_true_iff in H as [Hl Hu]; apply Z.leb_le in Hl; apply Z.leb_le in Hu.
  rewrite Hp; auto.
Qed.
Lemma progress_checked_uncounted program exit rows sites ranks cap s t :
  progress_check program exit rows sites ranks cap = true -> values_gamma rows s ->
  loop_step program s t -> potential_increment sites s t = 0 ->
  potential_offset ranks (loop_pc t) < potential_offset ranks (loop_pc s).
Proof.
  unfold progress_check; repeat rewrite andb_true_iff; intros [_ Hrows] [a [Ha Hg]] Hstep Hzero.
  apply forallb_forall with (x:=a) in Hrows; [|exact Ha].
  unfold progress_check_row in Hrows; apply andb_true_iff in Hrows as [_ Hrows].
  destruct Hg as [Hp [Hz Hregs]].
  assert (Hg : value_gamma a s) by (split; [exact Hp|]; split; assumption).
  unfold potential_increment in Hzero; rewrite Hp in Hzero.
  destruct (existsb (Z.eqb (value_pc a)) sites) eqn:E; [discriminate|].
  destruct (program (value_pc a)) as [ins|] eqn:Hi.
  - destruct (value_successors program a) as [outputs|] eqn:Ho; [|discriminate].
    destruct (value_successors_sound _ _ _ _ _ Hg Ho Hstep) as [b [Hb [Ht _]]].
    apply forallb_forall with (x:=b) in Hrows; [|exact Hb].
    apply Z.ltb_lt in Hrows; now rewrite Ht, Hp.
  - unfold loop_step, loop_next in Hstep; rewrite Hp, Hi in Hstep; discriminate.
Qed.

(* Expose the existing count check's semantic premises for composition; no
   count producer or inferred least-invariant premise appears here. *)
Lemma potential_checked_values program exit initial rows sites r offsets upper :
  potential_check program exit initial rows sites r offsets upper = true ->
  value_check program exit initial rows = true.
Proof. unfold potential_check; apply affine_checked_values. Qed.

Lemma potential_checked_nonnegative program exit initial rows sites r offsets upper s :
  potential_check program exit initial rows sites r offsets upper = true -> values_gamma rows s ->
  0 <= assembly_potential r offsets s.
Proof.
  intros Hc Hs; rewrite <- single_affine_potential.
  eapply affine_checked_nonnegative; eauto.
Qed.

Lemma potential_checked_local program exit initial rows sites r offsets upper s t :
  potential_check program exit initial rows sites r offsets upper = true -> values_gamma rows s ->
  loop_step program s t ->
  0 <= potential_increment sites s t /\
  assembly_potential r offsets t + potential_increment sites s t <= assembly_potential r offsets s.
Proof.
  intros Hc Hs Hstep; rewrite <- !single_affine_potential.
  eapply affine_checked_local; eauto.
Qed.

Lemma assembly_total_initial program exit initial rows sites r offsets upper ranks cap s :
  assembly_total_check program exit initial rows sites r offsets upper ranks cap = true ->
  value_gamma initial s -> values_gamma rows s.
Proof.
  unfold assembly_total_check; rewrite andb_true_iff; intros [Hc _] Hs.
  apply potential_checked_values in Hc; unfold value_check in Hc.
  apply andb_true_iff in Hc as [Hinit _]; eapply value_covered_sound; eauto.
Qed.
Lemma assembly_total_closed program exit initial rows sites r offsets upper ranks cap :
  assembly_total_check program exit initial rows sites r offsets upper ranks cap = true ->
  count_invariant_closed (loop_step program) (values_gamma rows).
Proof.
  unfold assembly_total_check; rewrite andb_true_iff; intros [Hc _] s t Hs Hstep.
  eapply value_check_closed; [eapply potential_checked_values; exact Hc|exact Hs|exact Hstep].
Qed.
Theorem assembly_total_rank_decreases program exit initial rows sites r offsets upper ranks cap s t :
  assembly_total_check program exit initial rows sites r offsets upper ranks cap = true ->
  values_gamma rows s -> loop_step program s t ->
  (assembly_total_rank r offsets ranks cap t < assembly_total_rank r offsets ranks cap s)%nat.
Proof.
  intros Hcheck Hs Hstep.
  pose proof (assembly_total_closed _ _ _ _ _ _ _ _ _ _ Hcheck _ _ Hs Hstep) as Ht.
  unfold assembly_total_check in Hcheck; apply andb_true_iff in Hcheck as [Hc Hp].
  unfold assembly_total_rank; eapply counted_progress_decreases with (charge:=potential_increment sites s t).
  - eapply progress_checked_cap; eauto.
  - eapply potential_checked_nonnegative; eauto.
  - eapply potential_checked_nonnegative; eauto.
  - eapply progress_checked_bounds; eauto.
  - eapply progress_checked_bounds; eauto.
  - unfold potential_increment; destruct (existsb (Z.eqb (loop_pc s)) sites); auto.
  - eapply potential_checked_local; eauto.
  - eapply progress_checked_uncounted; eauto.
Qed.

Theorem assembly_total_terminal_iff program exit initial rows sites r offsets upper ranks cap s :
  assembly_total_check program exit initial rows sites r offsets upper ranks cap = true ->
  values_gamma rows s -> (loop_pc s = exit <-> loop_next program s = None).
Proof.
  unfold assembly_total_check; rewrite andb_true_iff; intros [Hc Hp] Hs; split.
  - intro He; unfold loop_next; rewrite He, (progress_checked_exit _ _ _ _ _ _ Hp); reflexivity.
  - intro Hnone; destruct (value_check_progress _ _ _ _ _ (potential_checked_values _ _ _ _ _ _ _ _ Hc) Hs)
      as [He|[t Hstep]]; [exact He|].
    unfold loop_step in Hstep; rewrite Hnone in Hstep; discriminate.
Qed.

Theorem assembly_total_terminates program exit initial rows sites r offsets upper ranks cap s :
  assembly_total_check program exit initial rows sites r offsets upper ranks cap = true ->
  value_gamma initial s -> exists t count length,
    counted_path (loop_step program) (potential_increment sites) s t count length /\
    loop_pc t = exit /\ loop_next program t = None /\ 0 <= count <= upper.
Proof.
  intros Hcheck Hi.
  assert (Hclosed := assembly_total_closed _ _ _ _ _ _ _ _ _ _ Hcheck).
  assert (Hinitial := assembly_total_initial _ _ _ _ _ _ _ _ _ _ _ Hcheck Hi).
  pose proof (assembly_total_rank_decreases program exit initial rows sites r offsets upper ranks cap) as Hdecreases.
  assert (Hvalues : value_check program exit initial rows = true).
  { unfold assembly_total_check in Hcheck; apply andb_true_iff in Hcheck as [Hc _].
    eapply potential_checked_values; exact Hc. }
  destruct (ranked_terminal_path (loop_step program) (values_gamma rows) (fun t => loop_pc t=exit)
    (assembly_total_rank r offsets ranks cap) Hclosed (fun x y => Hdecreases x y Hcheck)
    (fun x => value_check_progress _ _ _ _ x Hvalues) (potential_increment sites) s Hinitial)
    as [t [count [length [Hpath Hexit]]]].
  exists t,count,length; split; [exact Hpath|]; split; [exact Hexit|]; split.
  - apply (assembly_total_terminal_iff _ _ _ _ _ _ _ _ _ _ _ Hcheck).
    + eapply counted_path_invariant; eauto.
    + exact Hexit.
  - unfold assembly_total_check in Hcheck; apply andb_true_iff in Hcheck as [Hc _].
    eapply potential_check_prefix_bound; eauto.
Qed.

Theorem assembly_total_no_infinite program exit initial rows sites r offsets upper ranks cap run :
  assembly_total_check program exit initial rows sites r offsets upper ranks cap = true ->
  value_gamma initial (run 0%nat) ->
  ~ (forall n, loop_step program (run n) (run (S n))).
Proof.
  intros Hcheck Hi.
  eapply ranked_no_infinite with (invariant:=values_gamma rows) (rank:=assembly_total_rank r offsets ranks cap).
  - eapply assembly_total_closed; exact Hcheck.
  - intros s t Hs Ht; eapply assembly_total_rank_decreases; eauto.
  - eapply assembly_total_initial; eauto.
Qed.

Theorem assembly_total_maximal_finite program exit initial rows sites r offsets upper ranks cap s t count length :
  assembly_total_check program exit initial rows sites r offsets upper ranks cap = true ->
  value_gamma initial s ->
  counted_path (loop_step program) (potential_increment sites) s t count length ->
  loop_next program t = None -> loop_pc t = exit /\ 0 <= count <= upper.
Proof.
  intros Hcheck Hi Hpath Hnone; split.
  - apply (assembly_total_terminal_iff _ _ _ _ _ _ _ _ _ _ _ Hcheck); [|exact Hnone].
    eapply counted_path_invariant; [eapply assembly_total_closed; exact Hcheck|exact Hpath|].
    eapply assembly_total_initial; eauto.
  - unfold assembly_total_check in Hcheck; apply andb_true_iff in Hcheck as [Hc _].
    eapply potential_check_prefix_bound; eauto.
Qed.

(* A bound on architectural instruction steps, not cycles or WCET. It follows
   from the combined rank, rather than any per-instruction timing constant. *)
Theorem assembly_total_prefix_length program exit initial rows sites r offsets upper ranks cap s t count length :
  assembly_total_check program exit initial rows sites r offsets upper ranks cap = true ->
  value_gamma initial s ->
  counted_path (loop_step program) (potential_increment sites) s t count length ->
  (length <= Z.to_nat ((cap+1)*upper+cap))%nat.
Proof.
  intros Hcheck Hi Hpath.
  pose proof (assembly_total_initial _ _ _ _ _ _ _ _ _ _ _ Hcheck Hi) as Hinitial.
  assert (Hlen : (assembly_total_rank r offsets ranks cap t + length <=
    assembly_total_rank r offsets ranks cap s)%nat).
  { eapply ranked_prefix_length; [eapply assembly_total_closed; exact Hcheck| |exact Hpath|exact Hinitial].
    intros x y Hx Hxy; eapply assembly_total_rank_decreases; eauto. }
  unfold assembly_total_check in Hcheck; apply andb_true_iff in Hcheck as [Hc Hp].
  pose proof (progress_checked_cap _ _ _ _ _ _ Hp) as Hcap.
  pose proof (progress_checked_bounds _ _ _ _ _ _ _ Hp Hinitial) as Hrank.
  pose proof (potential_checked_nonnegative _ _ _ _ _ _ _ _ _ Hc Hinitial) as Hnonneg.
  assert (Hu : assembly_potential r offsets s <= upper).
  { rewrite <- single_affine_potential. eapply affine_checked_initial_upper; eauto. }
  assert (Hupper : (assembly_total_rank r offsets ranks cap s <=
    Z.to_nat ((cap+1)*upper+cap))%nat).
  { unfold assembly_total_rank, counted_progress_rank; apply Z2Nat.inj_le; nia. }
  lia.
Qed.
