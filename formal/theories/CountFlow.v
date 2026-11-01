(* BSD-3-Clause; see formal/LICENSE.
   Checked projection of the traversal-count graph onto the costed flow graph.
   This establishes graph-component correspondence, not machine CFG admission.
   List access is a reference specification; CountFlowArray supplies the
   executable indexed refinement. *)
From Stdlib Require Import Lists.List ZArith QArith Qring Bool Lia Lra.
From WcetProof Require Import Count Flow.
Import ListNotations.
Open Scope Q_scope.

Definition count_flow_project (projection : list nat) (node : nat) : nat :=
  nth node projection 0%nat.
Definition count_flow_entry_ok (cg : count_graph) (fg : flow_graph)
    (project : nat -> nat) (node : nat) : bool :=
  if Nat.ltb node (count_nodes cg) then Nat.eqb (project node) (flow_entry fg) else false.
Definition count_flow_edge_ok_size (cg : count_graph) (fg : flow_graph) (edge_count : nat)
    (project : nat -> nat) (edge_at : nat -> flow_edge) (e : count_edge) : bool :=
  if Nat.ltb (count_source e) (count_nodes cg) && Nat.ltb (count_target e) (count_nodes cg) then
    match count_dimension e with
    | None => Nat.eqb (project (count_source e)) (project (count_target e))
    | Some d =>
      if Nat.ltb d (count_dimensions cg) && Nat.ltb d edge_count then
        let edge := edge_at d in
        Nat.ltb (flow_source edge) (flow_vertices fg) &&
        Nat.ltb (flow_target edge) (flow_vertices fg) &&
        Nat.eqb (project (count_source e)) (flow_source edge) &&
        Nat.eqb (project (count_target e)) (flow_target edge)
      else false
    end
  else false.
Definition count_flow_edge_ok cg fg project edge_at e :=
  count_flow_edge_ok_size cg fg (flow_size fg) project edge_at e.
Definition count_flow_shape_ok (cg : count_graph) (fg : flow_graph) (projection : list nat) : bool :=
  Nat.eqb (length projection) (count_nodes cg) &&
  Nat.eqb (count_dimensions cg) (flow_size fg) &&
  Nat.ltb (flow_entry fg) (flow_vertices fg) &&
  Nat.ltb (flow_exit fg) (flow_vertices fg).
Definition check_count_flow (cg : count_graph) (fg : flow_graph) (projection : list nat) : bool :=
  count_flow_shape_ok cg fg projection &&
  forallb (fun vertex => Nat.ltb vertex (flow_vertices fg)) projection &&
  forallb (count_flow_entry_ok cg fg (count_flow_project projection)) (count_entries cg) &&
  forallb (count_flow_edge_ok cg fg (count_flow_project projection) (flow_edge_at fg)) (count_edges cg).

Lemma count_flow_checked_components cg fg projection : check_count_flow cg fg projection = true ->
  count_flow_shape_ok cg fg projection = true /\
  forallb (fun vertex => Nat.ltb vertex (flow_vertices fg)) projection = true /\
  forallb (count_flow_entry_ok cg fg (count_flow_project projection)) (count_entries cg) = true /\
  forallb (count_flow_edge_ok cg fg (count_flow_project projection) (flow_edge_at fg)) (count_edges cg) = true.
Proof. unfold check_count_flow; repeat rewrite Bool.andb_true_iff; tauto. Qed.
Lemma count_flow_shape_checked cg fg projection : count_flow_shape_ok cg fg projection = true ->
  length projection = count_nodes cg /\ count_dimensions cg = flow_size fg /\
  (flow_entry fg < flow_vertices fg)%nat /\ (flow_exit fg < flow_vertices fg)%nat.
Proof.
  unfold count_flow_shape_ok; repeat rewrite Bool.andb_true_iff.
  rewrite !Nat.eqb_eq, !Nat.ltb_lt; tauto.
Qed.
Lemma count_flow_checked_node cg fg projection node : check_count_flow cg fg projection = true ->
  (node < count_nodes cg)%nat -> (count_flow_project projection node < flow_vertices fg)%nat.
Proof.
  intros Hcheck Hnode.
  destruct (count_flow_checked_components _ _ _ Hcheck) as [Hshape [Hnodes _]].
  destruct (count_flow_shape_checked _ _ _ Hshape) as [Hlen _].
  apply Nat.ltb_lt; apply forallb_forall with (x := count_flow_project projection node) in Hnodes.
  - exact Hnodes.
  - unfold count_flow_project; apply nth_In; lia.
Qed.
Lemma count_flow_checked_entry cg fg projection node : check_count_flow cg fg projection = true ->
  In node (count_entries cg) ->
  (node < count_nodes cg)%nat /\ count_flow_project projection node = flow_entry fg.
Proof.
  intros Hcheck Hin; destruct (count_flow_checked_components _ _ _ Hcheck) as [_ [_ [Hentries _]]].
  apply forallb_forall with (x := node) in Hentries; [|exact Hin].
  unfold count_flow_entry_ok in Hentries.
  destruct (Nat.ltb node (count_nodes cg)) eqn:Hnode; [|discriminate].
  apply Nat.ltb_lt in Hnode; apply Nat.eqb_eq in Hentries; auto.
Qed.
Lemma count_flow_checked_edge cg fg projection e : check_count_flow cg fg projection = true ->
  In e (count_edges cg) ->
  (count_source e < count_nodes cg)%nat /\ (count_target e < count_nodes cg)%nat /\
  match count_dimension e with
  | None => count_flow_project projection (count_source e) = count_flow_project projection (count_target e)
  | Some d => (d < count_dimensions cg)%nat /\ (d < flow_size fg)%nat /\
      (flow_source (flow_edge_at fg d) < flow_vertices fg)%nat /\
      (flow_target (flow_edge_at fg d) < flow_vertices fg)%nat /\
      count_flow_project projection (count_source e) = flow_source (flow_edge_at fg d) /\
      count_flow_project projection (count_target e) = flow_target (flow_edge_at fg d)
  end.
Proof.
  intros Hcheck Hin; destruct (count_flow_checked_components _ _ _ Hcheck) as [_ [_ [_ Hedges]]].
  apply forallb_forall with (x := e) in Hedges; [|exact Hin].
  unfold count_flow_edge_ok, count_flow_edge_ok_size in Hedges.
  destruct (Nat.ltb (count_source e) (count_nodes cg) && Nat.ltb (count_target e) (count_nodes cg)) eqn:Hnodes;
    [|discriminate].
  apply Bool.andb_true_iff in Hnodes; destruct Hnodes as [Hs Ht]; apply Nat.ltb_lt in Hs; apply Nat.ltb_lt in Ht.
  split; [exact Hs|]; split; [exact Ht|].
  destruct (count_dimension e) as [d|]; [|now apply Nat.eqb_eq in Hedges].
  destruct (Nat.ltb d (count_dimensions cg) && Nat.ltb d (flow_size fg)) eqn:Hd; [|discriminate].
  rewrite Bool.andb_true_iff, !Nat.ltb_lt in Hd.
  repeat rewrite Bool.andb_true_iff in Hedges; rewrite !Nat.ltb_lt, !Nat.eqb_eq in Hedges; tauto.
Qed.

Definition count_flow_charge (fg : flow_graph) (c : nat -> Z) : Q :=
  flow_objective fg (fun i => inject_Z (c i)).

Theorem checked_count_prefix_projects cg fg projection : check_count_flow cg fg projection = true ->
  forall node c steps, count_prefix cg node c steps ->
  exists flow_counts charge,
    flow_prefix fg (count_flow_project projection node) flow_counts charge /\
    (forall i, flow_counts i == inject_Z (c i)) /\ charge == count_flow_charge fg c.
Proof.
  intros Hcheck node c steps Hprefix; induction Hprefix.
  - exists (fun _ => 0), 0; split.
    + rewrite (proj2 (count_flow_checked_entry _ _ _ _ Hcheck H)); constructor.
    + split; [intros; reflexivity|]. unfold count_flow_charge, flow_objective.
      transitivity (flow_sum (flow_size fg) (fun _ => 0)); [symmetry; apply flow_sum_zero|].
      apply flow_sum_ext; intros; ring.
  - destruct IHHprefix as [fc [charge [Hp [Hcounts Hcharge]]]].
    pose proof (count_flow_checked_edge _ _ _ _ Hcheck H) as [_ [_ Hedge]].
    destruct (count_dimension e) as [d|] eqn:Hdim.
    + destruct Hedge as [Hd [Hflow [Hs [Ht [Hsource Htarget]]]]].
      exists (fun i => fc i + flow_delta d i), (charge + inject_Z (flow_cost (flow_edge_at fg d))).
      assert (Hnext : flow_prefix fg (count_flow_project projection (count_target e))
        (fun i => fc i + flow_delta d i) (charge + inject_Z (flow_cost (flow_edge_at fg d)))).
      { rewrite Htarget; apply FlowStep; [exact Hflow|now rewrite <- Hsource]. }
      assert (Hnext_counts : forall i, fc i + flow_delta d i == inject_Z (c i + count_increment e i)).
      { intro i; rewrite Hcounts, inject_Z_plus.
        unfold flow_delta, count_increment; rewrite Hdim, Nat.eqb_sym.
        destruct (Nat.eqb d i); reflexivity. }
      split; [exact Hnext|]; split; [exact Hnext_counts|].
      transitivity (flow_objective fg (fun i => fc i + flow_delta d i)).
      * eapply flow_prefix_charge; exact Hnext.
      * unfold count_flow_charge, flow_objective; apply flow_sum_ext; intros i Hi.
        rewrite Hnext_counts; reflexivity.
    + exists fc, charge.
      assert (Hsame : forall i, fc i == inject_Z (c i + count_increment e i)).
      { intro i; unfold count_increment; rewrite Hdim, Z.add_0_r; apply Hcounts. }
      split; [now rewrite <- Hedge|]; split; [exact Hsame|].
      transitivity (flow_objective fg fc); [eapply flow_prefix_charge; exact Hp|].
      unfold count_flow_charge, flow_objective; apply flow_sum_ext; intros i Hi; rewrite Hsame; reflexivity.
Qed.

Definition count_flow_capacities (cg : count_graph) (cw : count_witness) (fg : flow_graph) : Prop :=
  count_dimensions cg = flow_size fg /\
  forall i, (i < flow_size fg)%nat -> count_bound cw i = flow_capacity (flow_edge_at fg i).

Theorem checked_count_flow_completed_bound cg cw fg fw projection node c steps :
  check_count cg cw = true -> check_count_flow cg fg projection = true -> check_flow fg fw = true ->
  count_flow_capacities cg cw fg -> count_prefix cg node c steps ->
  count_flow_project projection node = flow_exit fg -> count_flow_charge fg c <= flow_claimed fw.
Proof.
  intros Hcount Hprojection Hflow [Hdimensions Hcaps] Hprefix Hexit.
  destruct (checked_count_prefix_projects _ _ _ Hprojection _ _ _ Hprefix)
    as [fc [charge [Hp [Hcounts Hcharge]]]].
  rewrite Hexit in Hp; rewrite <- Hcharge.
  eapply checked_flow_bounds_completed_path; [exact Hflow|exact Hp|].
  intros i Hi; rewrite Hcounts, <- Hcaps by exact Hi.
  rewrite <- Zle_Qle; apply (checked_prefix_bound _ _ Hcount _ _ _ Hprefix); lia.
Qed.
