(* BSD-3-Clause; see formal/LICENSE.
   Exact traversal-count certificates.  This is a graph-level component:
   the machine-to-graph coverage theorem is a separate obligation.
   Lists provide a checked reference representation; their indexed access is
   not advertised as the final constant-time array refinement. *)
From Stdlib Require Import Lists.List ZArith Bool Lia.
Import ListNotations.
Open Scope Z_scope.

Record count_edge := CountEdge {
  count_source : nat;
  count_target : nat;
  count_dimension : option nat
}.

Record count_graph := CountGraph {
  count_nodes : nat;
  count_dimensions : nat;
  count_entries : list nat;
  count_edges : list count_edge
}.

Record count_witness := CountWitness {
  count_rows : list (list Z);
  count_upper : list Z
}.

Definition count_row (w : count_witness) (v d : nat) : Z :=
  nth d (nth v (count_rows w) []) 0.
Definition count_bound (w : count_witness) (d : nat) : Z :=
  nth d (count_upper w) 0.
Definition count_increment (e : count_edge) (d : nat) : Z :=
  match count_dimension e with
  | Some k => if Nat.eqb k d then 1 else 0
  | None => 0
  end.

Definition count_valid_edge (g : count_graph) (e : count_edge) : bool :=
  Nat.ltb (count_source e) (count_nodes g) &&
  Nat.ltb (count_target e) (count_nodes g) &&
  match count_dimension e with
  | Some d => Nat.ltb d (count_dimensions g)
  | None => true
  end.

Definition count_graph_ok (g : count_graph) : bool :=
  Nat.ltb 0 (count_nodes g) &&
  negb (Nat.eqb (length (count_entries g)) 0) &&
  forallb (fun v => Nat.ltb v (count_nodes g)) (count_entries g) &&
  forallb (count_valid_edge g) (count_edges g).

Definition count_shape_ok (g : count_graph) (w : count_witness) : bool :=
  Nat.eqb (length (count_rows w)) (count_nodes g) &&
  Nat.eqb (length (count_upper w)) (count_dimensions g) &&
  forallb (fun row => Nat.eqb (length row) (count_dimensions g)) (count_rows w).

Definition count_rows_ok (g : count_graph) (w : count_witness) : bool :=
  forallb (fun d => Z.leb 0 (count_bound w d)) (seq 0 (count_dimensions g)) &&
  forallb (fun v =>
    forallb (fun d => Z.leb 0 (count_row w v d) &&
      Z.leb (count_row w v d) (count_bound w d))
      (seq 0 (count_dimensions g))) (seq 0 (count_nodes g)).

Definition count_transfers_ok (g : count_graph) (w : count_witness) : bool :=
  forallb (fun e => forallb (fun d =>
    Z.leb (count_row w (count_source e) d + count_increment e d)
      (count_row w (count_target e) d))
    (seq 0 (count_dimensions g))) (count_edges g).

Definition check_count (g : count_graph) (w : count_witness) : bool :=
  count_graph_ok g && count_shape_ok g w &&
  count_rows_ok g w && count_transfers_ok g w.

Lemma count_checked_components g w : check_count g w = true ->
  count_graph_ok g = true /\ count_shape_ok g w = true /\
  count_rows_ok g w = true /\ count_transfers_ok g w = true.
Proof. unfold check_count; repeat rewrite andb_true_iff; tauto. Qed.

Lemma count_entry_valid g v : count_graph_ok g = true ->
  In v (count_entries g) -> (v < count_nodes g)%nat.
Proof.
  unfold count_graph_ok; repeat rewrite andb_true_iff.
  intros [[[Hpos Hentries] Hvalid] Hedges] Hin.
  apply forallb_forall with (x := v) in Hvalid; [|exact Hin].
  now apply Nat.ltb_lt in Hvalid.
Qed.

Lemma count_edge_valid g e : count_graph_ok g = true ->
  In e (count_edges g) ->
  (count_source e < count_nodes g)%nat /\
  (count_target e < count_nodes g)%nat.
Proof.
  unfold count_graph_ok; repeat rewrite andb_true_iff.
  intros [[[Hpos Hentries] Hvalid] Hedges] Hin.
  apply forallb_forall with (x := e) in Hedges; [|exact Hin].
  unfold count_valid_edge in Hedges.
  repeat rewrite andb_true_iff in Hedges.
  destruct Hedges as [[Hs Ht] Hd].
  apply Nat.ltb_lt in Hs; apply Nat.ltb_lt in Ht; auto.
Qed.

Lemma count_row_checked g w v d : count_rows_ok g w = true ->
  (v < count_nodes g)%nat -> (d < count_dimensions g)%nat ->
  0 <= count_row w v d /\ count_row w v d <= count_bound w d.
Proof.
  unfold count_rows_ok; rewrite andb_true_iff.
  intros [Hupper Hrows] Hv Hd.
  apply forallb_forall with (x := v) in Hrows; [|apply in_seq; lia].
  apply forallb_forall with (x := d) in Hrows; [|apply in_seq; lia].
  rewrite andb_true_iff in Hrows; destruct Hrows as [Hlo Hhi].
  apply Z.leb_le in Hlo; apply Z.leb_le in Hhi; auto.
Qed.

Lemma count_transfer_checked g w e d : count_transfers_ok g w = true ->
  In e (count_edges g) -> (d < count_dimensions g)%nat ->
  count_row w (count_source e) d + count_increment e d <=
    count_row w (count_target e) d.
Proof.
  unfold count_transfers_ok; intros H He Hd.
  apply forallb_forall with (x := e) in H; [|exact He].
  apply forallb_forall with (x := d) in H; [|apply in_seq; lia].
  now apply Z.leb_le in H.
Qed.

Inductive count_prefix (g : count_graph) : nat -> (nat -> Z) -> nat -> Prop :=
| CountInitial : forall v, In v (count_entries g) ->
    count_prefix g v (fun _ => 0) 0
| CountStep : forall e c steps,
    count_prefix g (count_source e) c steps ->
    In e (count_edges g) ->
    count_prefix g (count_target e)
      (fun d => c d + count_increment e d) (S steps).

Theorem checked_prefix_invariant g w : check_count g w = true ->
  forall v c steps, count_prefix g v c steps ->
  (v < count_nodes g)%nat /\
  forall d, (d < count_dimensions g)%nat -> c d <= count_row w v d.
Proof.
  intro Hcheck.
  destruct (count_checked_components _ _ Hcheck) as [Hg [Hshape [Hr Ht]]].
  intros v c steps Hp; induction Hp.
  - split.
    + eapply count_entry_valid; eauto.
    + intros d Hd.
      pose proof (count_entry_valid _ _ Hg H) as Hv.
      exact (proj1 (count_row_checked _ _ _ _ Hr Hv Hd)).
  - destruct IHHp as [Hs Hinv].
    destruct (count_edge_valid _ _ Hg H) as [_ Hdnode].
    split; [exact Hdnode|].
    intros d Hd; specialize (Hinv d Hd).
    pose proof (count_transfer_checked _ _ _ _ Ht H Hd); lia.
Qed.

Theorem checked_prefix_bound g w : check_count g w = true ->
  forall v c steps, count_prefix g v c steps ->
  forall d, (d < count_dimensions g)%nat -> c d <= count_bound w d.
Proof.
  intros Hcheck v c steps Hp d Hd.
  destruct (checked_prefix_invariant _ _ Hcheck _ _ _ Hp) as [Hv Hinv].
  destruct (count_checked_components _ _ Hcheck) as [_ [_ [Hr _]]].
  pose proof (count_row_checked _ _ _ _ Hr Hv Hd) as [_ Hupper].
  specialize (Hinv d Hd); lia.
Qed.

(* A separate epsilon rank discharges the progress issue which counter
   invariants alone cannot resolve.  It is not inferred from stabilization. *)
Definition count_rank (ranks : list nat) (v : nat) : nat := nth v ranks 0%nat.
Definition check_epsilon_rank (g : count_graph) (ranks : list nat) : bool :=
  Nat.eqb (length ranks) (count_nodes g) &&
  forallb (fun e => match count_dimension e with
    | None => Nat.ltb (count_rank ranks (count_target e))
        (count_rank ranks (count_source e))
    | Some _ => true
    end) (count_edges g).

Inductive epsilon_path (g : count_graph) : nat -> nat -> nat -> Prop :=
| EpsilonRefl : forall v, epsilon_path g v v 0
| EpsilonStep : forall e target steps,
    In e (count_edges g) -> count_dimension e = None ->
    epsilon_path g (count_target e) target steps ->
    epsilon_path g (count_source e) target (S steps).

Lemma checked_epsilon_decreases g ranks e : check_epsilon_rank g ranks = true ->
  In e (count_edges g) -> count_dimension e = None ->
  (count_rank ranks (count_target e) < count_rank ranks (count_source e))%nat.
Proof.
  unfold check_epsilon_rank; rewrite andb_true_iff; intros [_ H] He Hnone.
  apply forallb_forall with (x := e) in H; [|exact He].
  rewrite Hnone in H; now apply Nat.ltb_lt in H.
Qed.

Theorem checked_epsilon_path_bound g ranks : check_epsilon_rank g ranks = true ->
  forall source target steps, epsilon_path g source target steps ->
  (steps + count_rank ranks target <= count_rank ranks source)%nat.
Proof.
  intros Hcheck source target steps Hp; induction Hp; [lia|].
  pose proof (checked_epsilon_decreases _ _ _ Hcheck H H0); lia.
Qed.

Theorem checked_no_infinite_epsilon_path g ranks :
  check_epsilon_rank g ranks = true ->
  ~ exists states : nat -> nat, forall k,
      exists e, In e (count_edges g) /\ count_dimension e = None /\
        count_source e = states k /\ count_target e = states (S k).
Proof.
  intros Hcheck [states Hsteps].
  assert (Hfall : forall k, (k + count_rank ranks (states k) <=
      count_rank ranks (states 0%nat))%nat).
  { intro k; induction k; [lia|].
    destruct (Hsteps k) as [e [He [Hnone [Hs Ht]]]].
    pose proof (checked_epsilon_decreases _ _ _ Hcheck He Hnone) as Hlt.
    rewrite Hs, Ht in Hlt; lia. }
  specialize (Hfall (S (count_rank ranks (states 0%nat)))); lia.
Qed.

Fixpoint count_sum (n : nat) (c : nat -> Z) : Z :=
  match n with O => 0 | S k => count_sum k c + c k end.

Lemma count_sum_add n c d : count_sum n (fun i => c i + d i) =
  count_sum n c + count_sum n d.
Proof. induction n; simpl; lia. Qed.
Lemma count_sum_zero n : count_sum n (fun _ => 0) = 0.
Proof. induction n; simpl; lia. Qed.
Lemma count_sum_le n c d : (forall i, (i < n)%nat -> c i <= d i) ->
  count_sum n c <= count_sum n d.
Proof.
  induction n; simpl; intro H; [lia|].
  assert (count_sum n c <= count_sum n d) by (apply IHn; intros; apply H; lia).
  specialize (H n ltac:(lia)); lia.
Qed.
Lemma count_delta_outside n k : (n <= k)%nat ->
  count_sum n (fun i => if Nat.eqb k i then 1 else 0) = 0.
Proof.
  induction n; simpl; intro H; [reflexivity|].
  assert (Nat.eqb k n = false) as Hneq by (apply Nat.eqb_neq; lia).
  rewrite Hneq, IHn by lia; lia.
Qed.
Lemma count_delta_inside n k : (k < n)%nat ->
  count_sum n (fun i => if Nat.eqb k i then 1 else 0) = 1.
Proof.
  induction n; simpl; intro H; [lia|].
  destruct (Nat.eq_dec k n) as [->|Hneq].
  - rewrite Nat.eqb_refl, count_delta_outside by lia; lia.
  - assert (Nat.eqb k n = false) as Hfalse by (apply Nat.eqb_neq; exact Hneq).
    rewrite Hfalse, IHn by lia; lia.
Qed.
Lemma count_valid_dimension g e : count_graph_ok g = true ->
  In e (count_edges g) -> forall d, count_dimension e = Some d ->
    (d < count_dimensions g)%nat.
Proof.
  unfold count_graph_ok; repeat rewrite andb_true_iff.
  intros [[[Hpos Hentries] Hnodes] Hedges] He d Hd.
  apply forallb_forall with (x := e) in Hedges; [|exact He].
  unfold count_valid_edge in Hedges; rewrite Hd in Hedges.
  repeat rewrite andb_true_iff in Hedges; destruct Hedges as [_ Hvalid].
  now apply Nat.ltb_lt in Hvalid.
Qed.
Lemma count_sum_increment g e : count_graph_ok g = true -> In e (count_edges g) ->
  count_sum (count_dimensions g) (count_increment e) =
  match count_dimension e with Some _ => 1 | None => 0 end.
Proof.
  intros Hg He; unfold count_increment.
  destruct (count_dimension e) eqn:Hd.
  - apply count_delta_inside; eapply count_valid_dimension; eauto.
  - apply count_sum_zero.
Qed.

Definition count_rank_max (ranks : list nat) : nat := fold_right Nat.max 0%nat ranks.
Lemma count_rank_bounded ranks v : (count_rank ranks v <= count_rank_max ranks)%nat.
Proof.
  unfold count_rank, count_rank_max; revert v.
  induction ranks as [|a rest IH]; intros [|v]; simpl; try lia.
  specialize (IH v); pose proof (Nat.le_max_r a (fold_right Nat.max 0%nat rest)); lia.
Qed.

Theorem checked_prefix_progress g ranks :
  count_graph_ok g = true -> check_epsilon_rank g ranks = true ->
  forall v c steps, count_prefix g v c steps ->
  Z.of_nat steps + Z.of_nat (count_rank ranks v) <=
    count_sum (count_dimensions g) c * (Z.of_nat (count_rank_max ranks) + 1) +
    Z.of_nat (count_rank_max ranks).
Proof.
  intros Hg Hr v c steps Hp; induction Hp.
  - rewrite count_sum_zero; simpl.
    apply Nat2Z.inj_le; apply count_rank_bounded.
  - rewrite count_sum_add, (count_sum_increment _ _ Hg H), Nat2Z.inj_succ.
    destruct (count_dimension e) eqn:Hd.
    + pose proof (count_rank_bounded ranks (count_target e)).
      pose proof (Nat2Z.is_nonneg (count_rank ranks (count_source e))).
      apply Nat2Z.inj_le in H0; nia.
    + pose proof (checked_epsilon_decreases _ _ _ Hr H Hd).
      apply Nat2Z.inj_lt in H0; nia.
Qed.

Theorem checked_prefix_length_bound g w ranks :
  check_count g w = true -> check_epsilon_rank g ranks = true ->
  forall v c steps, count_prefix g v c steps ->
  Z.of_nat steps <=
    count_sum (count_dimensions g) (count_bound w) *
      (Z.of_nat (count_rank_max ranks) + 1) + Z.of_nat (count_rank_max ranks).
Proof.
  intros Hcheck Hr v c steps Hp.
  destruct (count_checked_components _ _ Hcheck) as [Hg _].
  pose proof (checked_prefix_progress _ _ Hg Hr _ _ _ Hp) as Hprogress.
  assert (Hsum : count_sum (count_dimensions g) c <=
    count_sum (count_dimensions g) (count_bound w)).
  { apply count_sum_le; intros i Hi; eapply checked_prefix_bound; eauto. }
  pose proof (Nat2Z.is_nonneg (count_rank_max ranks)).
  pose proof (Nat2Z.is_nonneg (count_rank ranks v)); nia.
Qed.

(* This is the graph-level termination theorem.  An instantiation must prove
   that every machine step either advances this graph or belongs to a
   separately terminating local transfer. *)
Theorem checked_no_arbitrarily_long_prefix g w ranks :
  check_count g w = true -> check_epsilon_rank g ranks = true ->
  ~ (forall steps, exists v c, count_prefix g v c steps).
Proof.
  intros Hcheck Hr Hall.
  set (limit := count_sum (count_dimensions g) (count_bound w) *
    (Z.of_nat (count_rank_max ranks) + 1) + Z.of_nat (count_rank_max ranks)).
  destruct (Hall (S (Z.to_nat limit))) as [v [c Hp]].
  pose proof (checked_prefix_length_bound _ _ _ Hcheck Hr _ _ _ Hp) as Hbound.
  change (Z.of_nat (S (Z.to_nat limit)) <= limit) in Hbound.
  rewrite Nat2Z.inj_succ in Hbound.
  destruct (Z_le_gt_dec 0 limit).
  - rewrite Z2Nat.id in Hbound by assumption; lia.
  - pose proof (Nat2Z.is_nonneg (Z.to_nat limit)); lia.
Qed.
