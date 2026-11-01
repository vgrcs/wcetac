(* BSD-3-Clause; see formal/LICENSE.
   Exact bounded-network-flow certificate checking.  The graph, costs and
   capacities are INPUTS to this component, not facts established by it.
   The list representation is a proved executable reference specification;
   repeated indexed access and balance construction require array refinement
   before claiming the final O(V+E) implementation bound. *)
From Stdlib Require Import Lists.List ZArith QArith Qring Bool Lia Lra Psatz.
Import ListNotations.
Open Scope Q_scope.

Fixpoint flow_sum (n : nat) (f : nat -> Q) : Q :=
  match n with O => 0 | S k => flow_sum k f + f k end.

Lemma flow_sum_ext n f h : (forall i, (i < n)%nat -> f i == h i) ->
  flow_sum n f == flow_sum n h.
Proof. induction n; simpl; intros H; [reflexivity|].
  rewrite IHn; [rewrite H; [reflexivity|lia]|intros; apply H; lia]. Qed.
Lemma flow_sum_zero n : flow_sum n (fun _ => 0) == 0.
Proof. induction n; simpl; [reflexivity|rewrite IHn; ring]. Qed.
Lemma flow_sum_add n f h : flow_sum n (fun i => f i + h i) ==
  flow_sum n f + flow_sum n h.
Proof. induction n; simpl; [ring|rewrite IHn; ring]. Qed.
Lemma flow_sum_sub n f h : flow_sum n (fun i => f i - h i) ==
  flow_sum n f - flow_sum n h.
Proof. induction n; simpl; [ring|rewrite IHn; ring]. Qed.
Lemma flow_sum_scale n a f : flow_sum n (fun i => a * f i) ==
  a * flow_sum n f.
Proof. induction n; simpl; [ring|rewrite IHn; ring]. Qed.
Lemma flow_sum_le n f h : (forall i, (i < n)%nat -> f i <= h i) ->
  flow_sum n f <= flow_sum n h.
Proof. induction n; cbn [flow_sum]; intros H; [apply Qle_refl|].
  apply Qplus_le_compat.
  - apply IHn; intros; apply H; lia.
  - apply H; lia.
Qed.
Lemma flow_sum_swap n m f :
  flow_sum n (fun i => flow_sum m (fun j => f i j)) ==
  flow_sum m (fun j => flow_sum n (fun i => f i j)).
Proof.
  induction n; simpl.
  - symmetry; apply flow_sum_zero.
  - rewrite IHn; rewrite <- flow_sum_add; apply flow_sum_ext; intros; reflexivity.
Qed.

Lemma flow_sum_indicator_outside n k p : (n <= k)%nat ->
  flow_sum n (fun v => if Nat.eqb v k then p v else 0) == 0.
Proof.
  intro H; transitivity (flow_sum n (fun _ => 0)); [|apply flow_sum_zero].
  apply flow_sum_ext; intros i Hi.
  assert (Nat.eqb i k = false) as Heq by (apply Nat.eqb_neq; lia).
  rewrite Heq; reflexivity.
Qed.
Lemma flow_sum_indicator n k p : (k < n)%nat ->
  flow_sum n (fun v => if Nat.eqb v k then p v else 0) == p k.
Proof.
  induction n; [lia|]; intro H; simpl.
  destruct (Nat.eq_dec n k) as [->|Hne].
  - rewrite Nat.eqb_refl, flow_sum_indicator_outside by lia; ring.
  - assert (Nat.eqb n k = false) as Heq by (apply Nat.eqb_neq; exact Hne).
    rewrite Heq; rewrite IHn by lia; ring.
Qed.

Record flow_edge := FlowEdge {
  flow_source : nat;
  flow_target : nat;
  flow_capacity : Z;
  flow_cost : Z
}.
Record flow_graph := FlowGraph {
  flow_vertices : nat;
  flow_entry : nat;
  flow_exit : nat;
  flow_edges : list flow_edge
}.
Record flow_witness := FlowWitness {
  flow_columns : list nat;
  flow_primal : list Q;
  flow_potential : list Q;
  flow_lower : list Q;
  flow_upper : list Q;
  flow_claimed : Q
}.
Definition flow_size (g : flow_graph) := length (flow_edges g).
Definition flow_edge_at (g : flow_graph) (i : nat) : flow_edge :=
  nth i (flow_edges g) (FlowEdge 0%nat 0%nat 0%Z 0%Z).
Definition flow_x (w : flow_witness) (i : nat) : Q :=
  nth (nth i (flow_columns w) 0%nat) (flow_primal w) 0.
Definition flow_p (w : flow_witness) (v : nat) : Q := nth v (flow_potential w) 0.
Definition flow_l (w : flow_witness) (i : nat) : Q := nth i (flow_lower w) 0.
Definition flow_u (w : flow_witness) (i : nat) : Q := nth i (flow_upper w) 0.

Definition flow_incidence (e : flow_edge) (v : nat) : Q :=
  (if Nat.eqb v (flow_source e) then 1 else 0) -
  (if Nat.eqb v (flow_target e) then 1 else 0).
Definition flow_supply (g : flow_graph) (v : nat) : Q :=
  (if Nat.eqb v (flow_entry g) then 1 else 0) -
  (if Nat.eqb v (flow_exit g) then 1 else 0).
Definition flow_balance (g : flow_graph) (x : nat -> Q) (v : nat) : Q :=
  flow_sum (flow_size g) (fun i => flow_incidence (flow_edge_at g i) v * x i).
Definition flow_objective (g : flow_graph) (x : nat -> Q) : Q :=
  flow_sum (flow_size g) (fun i => inject_Z (flow_cost (flow_edge_at g i)) * x i).
Definition flow_dual_objective (g : flow_graph) (w : flow_witness) : Q :=
  flow_p w (flow_entry g) - flow_p w (flow_exit g) +
  flow_sum (flow_size g) (fun i => inject_Z (flow_capacity (flow_edge_at g i)) * flow_u w i).

Fixpoint flow_distinct (xs : list nat) : bool :=
  match xs with
  | [] => true
  | x :: rest => negb (existsb (Nat.eqb x) rest) && flow_distinct rest
  end.

Definition flow_graph_ok (g : flow_graph) : bool :=
  Nat.ltb (flow_entry g) (flow_vertices g) &&
  Nat.ltb (flow_exit g) (flow_vertices g) &&
  negb (Nat.eqb (flow_entry g) (flow_exit g)) &&
  forallb (fun e => Nat.ltb (flow_source e) (flow_vertices g) &&
    Nat.ltb (flow_target e) (flow_vertices g) &&
    Z.leb 0 (flow_capacity e) && Z.leb 0 (flow_cost e)) (flow_edges g).
Definition flow_shape_ok (g : flow_graph) (w : flow_witness) : bool :=
  Nat.eqb (length (flow_columns w)) (flow_size g) &&
  Nat.eqb (length (flow_primal w)) (flow_size g) &&
  Nat.eqb (length (flow_potential w)) (flow_vertices g) &&
  Nat.eqb (length (flow_lower w)) (flow_size g) &&
  Nat.eqb (length (flow_upper w)) (flow_size g) &&
  forallb (fun i => Nat.ltb i (flow_size g)) (flow_columns w) &&
  flow_distinct (flow_columns w).
Definition flow_primal_ok (g : flow_graph) (w : flow_witness) : bool :=
  forallb (fun i => Qle_bool 0 (flow_x w i) &&
    Qle_bool (flow_x w i) (inject_Z (flow_capacity (flow_edge_at g i))))
    (seq 0 (flow_size g)) &&
  forallb (fun v => Qeq_bool (flow_balance g (flow_x w) v) (flow_supply g v))
    (seq 0 (flow_vertices g)).
Definition flow_dual_ok (g : flow_graph) (w : flow_witness) : bool :=
  forallb (fun i =>
    Qle_bool 0 (flow_l w i) && Qle_bool 0 (flow_u w i) &&
    Qeq_bool (flow_p w (flow_source (flow_edge_at g i)) -
      flow_p w (flow_target (flow_edge_at g i)) - flow_l w i + flow_u w i)
      (inject_Z (flow_cost (flow_edge_at g i)))) (seq 0 (flow_size g)).
Definition flow_agreement_ok (g : flow_graph) (w : flow_witness) : bool :=
  Qeq_bool (flow_objective g (flow_x w)) (flow_dual_objective g w) &&
  Qeq_bool (flow_claimed w) (flow_objective g (flow_x w)).
Definition check_flow (g : flow_graph) (w : flow_witness) : bool :=
  flow_graph_ok g && flow_shape_ok g w && flow_primal_ok g w &&
  flow_dual_ok g w && flow_agreement_ok g w.

Definition flow_feasible (g : flow_graph) (x : nat -> Q) : Prop :=
  (forall i, (i < flow_size g)%nat ->
    0 <= x i /\ x i <= inject_Z (flow_capacity (flow_edge_at g i))) /\
  (forall v, (v < flow_vertices g)%nat -> flow_balance g x v == flow_supply g v).

Lemma flow_checked_components g w : check_flow g w = true ->
  flow_graph_ok g = true /\ flow_shape_ok g w = true /\
  flow_primal_ok g w = true /\ flow_dual_ok g w = true /\ flow_agreement_ok g w = true.
Proof. unfold check_flow; repeat rewrite andb_true_iff; tauto. Qed.

Lemma flow_graph_endpoints g i : flow_graph_ok g = true -> (i < flow_size g)%nat ->
  (flow_source (flow_edge_at g i) < flow_vertices g)%nat /\
  (flow_target (flow_edge_at g i) < flow_vertices g)%nat.
Proof.
  unfold flow_graph_ok; repeat rewrite andb_true_iff.
  intros [[[Ha Hb] Hneq] Hedges] Hi.
  apply forallb_forall with (x := flow_edge_at g i) in Hedges.
  - repeat rewrite andb_true_iff in Hedges.
    destruct Hedges as [[[Hs Ht] Hcap] Hcost].
    apply Nat.ltb_lt in Hs; apply Nat.ltb_lt in Ht; auto.
  - unfold flow_edge_at; apply nth_In; exact Hi.
Qed.
Lemma flow_graph_boundaries g : flow_graph_ok g = true ->
  (flow_entry g < flow_vertices g)%nat /\ (flow_exit g < flow_vertices g)%nat.
Proof.
  unfold flow_graph_ok; repeat rewrite andb_true_iff.
  intros [[[Ha Hb] Hneq] Hedges].
  apply Nat.ltb_lt in Ha; apply Nat.ltb_lt in Hb; auto.
Qed.

Lemma flow_primal_checked g w : flow_primal_ok g w = true -> flow_feasible g (flow_x w).
Proof.
  unfold flow_primal_ok, flow_feasible; rewrite andb_true_iff.
  intros [Hedges Hvertices]; split.
  - intros i Hi; apply forallb_forall with (x := i) in Hedges; [|apply in_seq; lia].
    rewrite andb_true_iff in Hedges; destruct Hedges as [Hlo Hhi].
    apply Qle_bool_iff in Hlo; apply Qle_bool_iff in Hhi; auto.
  - intros v Hv; apply forallb_forall with (x := v) in Hvertices; [|apply in_seq; lia].
    now apply Qeq_bool_iff in Hvertices.
Qed.

Lemma flow_dual_checked g w i : flow_dual_ok g w = true -> (i < flow_size g)%nat ->
  0 <= flow_l w i /\ 0 <= flow_u w i /\
  flow_p w (flow_source (flow_edge_at g i)) - flow_p w (flow_target (flow_edge_at g i)) -
    flow_l w i + flow_u w i == inject_Z (flow_cost (flow_edge_at g i)).
Proof.
  unfold flow_dual_ok; intros H Hi.
  apply forallb_forall with (x := i) in H; [|apply in_seq; lia].
  repeat rewrite andb_true_iff in H; destruct H as [[Hl Hu] Heq].
  apply Qle_bool_iff in Hl; apply Qle_bool_iff in Hu; apply Qeq_bool_iff in Heq; auto.
Qed.

Lemma flow_weighted_incidence g i p : flow_graph_ok g = true -> (i < flow_size g)%nat ->
  flow_sum (flow_vertices g) (fun v => p v * flow_incidence (flow_edge_at g i) v) ==
  p (flow_source (flow_edge_at g i)) - p (flow_target (flow_edge_at g i)).
Proof.
  intros Hg Hi; destruct (flow_graph_endpoints _ _ Hg Hi) as [Hs Ht].
  transitivity (flow_sum (flow_vertices g) (fun v =>
    (if Nat.eqb v (flow_source (flow_edge_at g i)) then p v else 0) -
    (if Nat.eqb v (flow_target (flow_edge_at g i)) then p v else 0))).
  - apply flow_sum_ext; intros v Hv; unfold flow_incidence.
    destruct (Nat.eqb v (flow_source (flow_edge_at g i)));
    destruct (Nat.eqb v (flow_target (flow_edge_at g i))); ring.
  - rewrite flow_sum_sub; rewrite !flow_sum_indicator by assumption; reflexivity.
Qed.

Lemma flow_weighted_conservation g x p : flow_graph_ok g = true -> flow_feasible g x ->
  flow_sum (flow_size g) (fun i =>
    (p (flow_source (flow_edge_at g i)) - p (flow_target (flow_edge_at g i))) * x i) ==
  p (flow_entry g) - p (flow_exit g).
Proof.
  intros Hg [Hbounds Hbalance].
  transitivity (flow_sum (flow_size g) (fun i =>
    flow_sum (flow_vertices g) (fun v => p v * flow_incidence (flow_edge_at g i) v * x i))).
  - apply flow_sum_ext; intros i Hi.
    rewrite <- (flow_weighted_incidence _ _ p Hg Hi).
    transitivity (flow_sum (flow_vertices g)
      (fun v => x i * (p v * flow_incidence (flow_edge_at g i) v))).
    + rewrite flow_sum_scale; ring.
    + apply flow_sum_ext; intros; ring.
  - rewrite flow_sum_swap.
    transitivity (flow_sum (flow_vertices g) (fun v => p v * flow_supply g v)).
    + apply flow_sum_ext; intros v Hv.
      transitivity (p v * flow_balance g x v).
      * unfold flow_balance; rewrite <- flow_sum_scale.
        apply flow_sum_ext; intros; ring.
      * rewrite Hbalance by exact Hv; reflexivity.
    + destruct (flow_graph_boundaries _ Hg) as [Ha Hb].
      transitivity (flow_sum (flow_vertices g) (fun v =>
        (if Nat.eqb v (flow_entry g) then p v else 0) -
        (if Nat.eqb v (flow_exit g) then p v else 0))).
      * apply flow_sum_ext; intros v Hv; unfold flow_supply.
        destruct (Nat.eqb v (flow_entry g)); destruct (Nat.eqb v (flow_exit g)); ring.
      * rewrite flow_sum_sub; rewrite !flow_sum_indicator by assumption; reflexivity.
Qed.

Theorem checked_flow_dual_upper_bound g w x :
  flow_graph_ok g = true -> flow_dual_ok g w = true -> flow_feasible g x ->
  flow_objective g x <= flow_dual_objective g w.
Proof.
  intros Hg Hd Hx.
  unfold flow_objective, flow_dual_objective.
  rewrite <- (flow_weighted_conservation g x (flow_p w) Hg Hx).
  rewrite <- flow_sum_add; apply flow_sum_le; intros i Hi.
  destruct (flow_dual_checked _ _ _ Hd Hi) as [Hl [Hu Heq]].
  destruct Hx as [Hbounds _]; destruct (Hbounds i Hi) as [Hlo Hhi].
  rewrite <- Heq.
  assert (0 <= flow_l w i * x i) by (apply Qmult_le_0_compat; assumption).
  assert (x i * flow_u w i <= inject_Z (flow_capacity (flow_edge_at g i)) * flow_u w i)
    by (apply Qmult_le_compat_r; assumption).
  nra.
Qed.

Theorem checked_flow_sound g w : check_flow g w = true ->
  flow_feasible g (flow_x w) /\
  flow_claimed w == flow_objective g (flow_x w) /\
  forall x, flow_feasible g x -> flow_objective g x <= flow_claimed w.
Proof.
  intro H; destruct (flow_checked_components _ _ H) as [Hg [Hs [Hp [Hd Ha]]]].
  pose proof (flow_primal_checked _ _ Hp) as Hfeasible.
  unfold flow_agreement_ok in Ha; rewrite andb_true_iff in Ha.
  destruct Ha as [Hobj Hclaim]; apply Qeq_bool_iff in Hobj; apply Qeq_bool_iff in Hclaim.
  split; [exact Hfeasible|]; split; [exact Hclaim|].
  intros x Hx; rewrite Hclaim, Hobj; eapply checked_flow_dual_upper_bound; eauto.
Qed.

(* Representation-independent dual theorem, used by the primitive-array
   implementation without converting its vectors back to lists at runtime. *)
Theorem flow_dual_function_bound g p lower upper x :
  flow_graph_ok g = true -> flow_feasible g x ->
  (forall i, (i < flow_size g)%nat ->
    0 <= lower i /\ 0 <= upper i /\
    p (flow_source (flow_edge_at g i)) - p (flow_target (flow_edge_at g i)) -
      lower i + upper i == inject_Z (flow_cost (flow_edge_at g i))) ->
  flow_objective g x <= p (flow_entry g) - p (flow_exit g) +
    flow_sum (flow_size g) (fun i => inject_Z (flow_capacity (flow_edge_at g i)) * upper i).
Proof.
  intros Hg Hx Hd; unfold flow_objective.
  rewrite <- (flow_weighted_conservation g x p Hg Hx).
  rewrite <- flow_sum_add; apply flow_sum_le; intros i Hi.
  destruct (Hd i Hi) as [Hl [Hu Heq]].
  destruct Hx as [Hbounds _]; destruct (Hbounds i Hi) as [Hlo Hhi].
  rewrite <- Heq.
  assert (0 <= lower i * x i) by (apply Qmult_le_0_compat; assumption).
  assert (x i * upper i <= inject_Z (flow_capacity (flow_edge_at g i)) * upper i)
    by (apply Qmult_le_compat_r; assumption).
  nra.
Qed.

Definition flow_delta (edge dimension : nat) : Q :=
  if Nat.eqb dimension edge then 1 else 0.

Lemma flow_sum_delta n i f : (i < n)%nat ->
  flow_sum n (fun j => f j * flow_delta i j) == f i.
Proof.
  intro Hi; transitivity (flow_sum n (fun j => if Nat.eqb j i then f j else 0)).
  - apply flow_sum_ext; intros j Hj; unfold flow_delta; destruct (Nat.eqb j i); ring.
  - apply flow_sum_indicator; exact Hi.
Qed.

Lemma flow_balance_increment g x i v : (i < flow_size g)%nat ->
  flow_balance g (fun j => x j + flow_delta i j) v ==
    flow_balance g x v + flow_incidence (flow_edge_at g i) v.
Proof.
  intro Hi; unfold flow_balance.
  transitivity (flow_sum (flow_size g) (fun j =>
    flow_incidence (flow_edge_at g j) v * x j + flow_incidence (flow_edge_at g j) v * flow_delta i j)).
  - apply flow_sum_ext; intros; ring.
  - rewrite flow_sum_add, flow_sum_delta by exact Hi; reflexivity.
Qed.

Lemma flow_objective_increment g x i : (i < flow_size g)%nat ->
  flow_objective g (fun j => x j + flow_delta i j) ==
    flow_objective g x + inject_Z (flow_cost (flow_edge_at g i)).
Proof.
  intro Hi; unfold flow_objective.
  transitivity (flow_sum (flow_size g) (fun j =>
    inject_Z (flow_cost (flow_edge_at g j)) * x j +
    inject_Z (flow_cost (flow_edge_at g j)) * flow_delta i j)).
  - apply flow_sum_ext; intros; ring.
  - rewrite flow_sum_add, flow_sum_delta by exact Hi; reflexivity.
Qed.

(* A path accumulates its actual traversal counts and the already established
   per-edge conservative charges.  This is not an assertion that a constant
   cost per machine instruction suffices: graph edges may represent distinct
   supplied timing-invariant obligations. *)
Inductive flow_prefix (g : flow_graph) : nat -> (nat -> Q) -> Q -> Prop :=
| FlowInitial : flow_prefix g (flow_entry g) (fun _ => 0) 0
| FlowStep : forall i counts charge,
    (i < flow_size g)%nat ->
    flow_prefix g (flow_source (flow_edge_at g i)) counts charge ->
    flow_prefix g (flow_target (flow_edge_at g i))
      (fun j => counts j + flow_delta i j)
      (charge + inject_Z (flow_cost (flow_edge_at g i))).

Lemma flow_prefix_nonnegative g v counts charge : flow_prefix g v counts charge ->
  forall i, 0 <= counts i.
Proof.
  intro Hp; induction Hp; intro j.
  - apply Qle_refl.
  - specialize (IHHp j); unfold flow_delta; destruct (Nat.eqb j i); lra.
Qed.

Lemma flow_prefix_conservation g v counts charge : flow_prefix g v counts charge ->
  forall vertex, flow_balance g counts vertex ==
    (if Nat.eqb vertex (flow_entry g) then 1 else 0) -
    (if Nat.eqb vertex v then 1 else 0).
Proof.
  intro Hp; induction Hp; intro vertex.
  - unfold flow_balance.
    transitivity (flow_sum (flow_size g) (fun _ => 0)).
    + apply flow_sum_ext; intros; ring.
    + rewrite flow_sum_zero; ring.
  - rewrite flow_balance_increment by assumption; rewrite IHHp.
    unfold flow_incidence; ring.
Qed.

Lemma flow_prefix_charge g v counts charge : flow_prefix g v counts charge ->
  charge == flow_objective g counts.
Proof.
  intro Hp; induction Hp.
  - unfold flow_objective; symmetry.
    transitivity (flow_sum (flow_size g) (fun _ => 0)).
    + apply flow_sum_ext; intros; ring.
    + apply flow_sum_zero.
  - rewrite flow_objective_increment by assumption; rewrite IHHp; reflexivity.
Qed.

Theorem flow_completed_path_feasible g counts charge :
  flow_prefix g (flow_exit g) counts charge ->
  (forall i, (i < flow_size g)%nat -> counts i <= inject_Z (flow_capacity (flow_edge_at g i))) ->
  flow_feasible g counts /\ charge == flow_objective g counts.
Proof.
  intros Hp Hcaps; split.
  - split.
    + intros i Hi; split; [eapply flow_prefix_nonnegative; eauto|apply Hcaps; exact Hi].
    + intros vertex Hv; unfold flow_supply; apply flow_prefix_conservation with (charge := charge); exact Hp.
  - apply flow_prefix_charge with (v := flow_exit g); exact Hp.
Qed.

Theorem checked_flow_bounds_completed_path g w counts charge :
  check_flow g w = true -> flow_prefix g (flow_exit g) counts charge ->
  (forall i, (i < flow_size g)%nat -> counts i <= inject_Z (flow_capacity (flow_edge_at g i))) ->
  charge <= flow_claimed w.
Proof.
  intros Hcheck Hp Hcaps.
  destruct (flow_completed_path_feasible _ _ _ Hp Hcaps) as [Hfeasible Hcharge].
  destruct (checked_flow_sound _ _ Hcheck) as [_ [_ Hbound]].
  rewrite Hcharge; apply Hbound; exact Hfeasible.
Qed.
