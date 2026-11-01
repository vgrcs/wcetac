(* BSD-3-Clause; see formal/LICENSE.
   Array-indexed count/flow graph correspondence. Both index tables are
   constructed by the checked converter. Guarded lookups never use list nth;
   flow edge count is cached before scanning count edges. Reported visits
   cover local node/entry/edge obligations, separately from conversion,
   structural shape scans and integer/index bit costs. *)
From Stdlib Require Import Lists.List ZArith QArith Bool Lia PArray Uint63.
From WcetProof Require Import Count Flow CountArray FlowArray CountFlow.
Import ListNotations.
Open Scope Q_scope.

Definition check_count_flow_indexed_with_work (cg : count_graph) (fg : flow_graph)
    (projection : list nat) : bool * nat :=
  if count_flow_shape_ok cg fg projection then
    match count_array_of_list 0%nat projection,
      count_array_of_list (FlowEdge 0%nat 0%nat 0%Z 0%Z) (flow_edges fg) with
    | Some nodes, Some edges =>
      let edge_count := flow_size fg in
      let node_work := count_scan_with_work
        (fun vertex => (Nat.ltb vertex (flow_vertices fg), 1%nat)) projection in
      let entry_work := count_scan_with_work
        (fun node => (count_flow_entry_ok cg fg (count_array_get nodes) node, 1%nat)) (count_entries cg) in
      let edge_work := count_scan_with_work
        (fun edge => (count_flow_edge_ok_size cg fg edge_count (count_array_get nodes)
          (count_array_get edges) edge, 1%nat)) (count_edges cg) in
      (fst node_work && fst entry_work && fst edge_work,
        (snd node_work + snd entry_work + snd edge_work)%nat)
    | _, _ => (false, 0%nat)
    end
  else (false, 0%nat).
Definition check_count_flow_indexed cg fg projection :=
  fst (check_count_flow_indexed_with_work cg fg projection).

Theorem check_count_flow_indexed_with_work_refines cg fg projection :
  fst (check_count_flow_indexed_with_work cg fg projection) = check_count_flow_indexed cg fg projection.
Proof. reflexivity. Qed.

Lemma count_flow_entry_array_refines cg fg projection nodes :
  List.length projection = count_nodes cg -> count_array_of_list 0%nat projection = Some nodes ->
  forall node, count_flow_entry_ok cg fg (count_array_get nodes) node =
    count_flow_entry_ok cg fg (count_flow_project projection) node.
Proof.
  intros Hlen Hconvert node; unfold count_flow_entry_ok.
  destruct (Nat.ltb node (count_nodes cg)) eqn:Hnode; [|reflexivity].
  apply Nat.ltb_lt in Hnode; unfold count_flow_project.
  rewrite (count_array_of_list_get _ _ _ _ Hconvert node) by lia; reflexivity.
Qed.
Lemma count_flow_edge_array_refines cg fg projection nodes edges :
  List.length projection = count_nodes cg -> count_array_of_list 0%nat projection = Some nodes ->
  count_array_of_list (FlowEdge 0%nat 0%nat 0%Z 0%Z) (flow_edges fg) = Some edges ->
  forall edge, count_flow_edge_ok_size cg fg (flow_size fg) (count_array_get nodes)
      (count_array_get edges) edge =
    count_flow_edge_ok cg fg (count_flow_project projection) (flow_edge_at fg) edge.
Proof.
  intros Hlen Hnodes Hedges edge; unfold count_flow_edge_ok, count_flow_edge_ok_size.
  destruct (Nat.ltb (count_source edge) (count_nodes cg) && Nat.ltb (count_target edge) (count_nodes cg)) eqn:Hbounds;
    [|reflexivity].
  rewrite Bool.andb_true_iff, !Nat.ltb_lt in Hbounds.
  unfold count_flow_project.
  rewrite (count_array_of_list_get _ _ _ _ Hnodes (count_source edge)) by lia.
  rewrite (count_array_of_list_get _ _ _ _ Hnodes (count_target edge)) by lia.
  destruct (count_dimension edge) as [dimension|]; [|reflexivity].
  destruct (Nat.ltb dimension (count_dimensions cg) && Nat.ltb dimension (flow_size fg)) eqn:Hdimension;
    [|reflexivity].
  rewrite Bool.andb_true_iff, !Nat.ltb_lt in Hdimension.
  unfold flow_edge_at.
  rewrite (count_array_of_list_get _ _ _ _ Hedges dimension) by (unfold flow_size in Hdimension; lia).
  reflexivity.
Qed.

Theorem check_count_flow_indexed_refines cg fg projection :
  check_count_flow_indexed cg fg projection = true -> check_count_flow cg fg projection = true.
Proof.
  unfold check_count_flow_indexed, check_count_flow_indexed_with_work.
  destruct (count_flow_shape_ok cg fg projection) eqn:Hshape; [|discriminate].
  destruct (count_array_of_list 0%nat projection) as [nodes|] eqn:Hnodes; [|discriminate].
  destruct (count_array_of_list (FlowEdge 0%nat 0%nat 0%Z 0%Z) (flow_edges fg)) as [edges|] eqn:Hedges; [|discriminate].
  cbn [fst]; rewrite !count_scan_with_work_boolean.
  intro H; unfold check_count_flow; rewrite Hshape; cbn [andb].
  destruct (count_flow_shape_checked _ _ _ Hshape) as [Hlen _].
  assert (Hentry : forallb
      (fun x => fst (count_flow_entry_ok cg fg (count_array_get nodes) x, 1%nat)) (count_entries cg) =
    forallb (count_flow_entry_ok cg fg (count_flow_project projection)) (count_entries cg)).
  { apply count_forallb_ext; intro node; cbn [fst]. eapply count_flow_entry_array_refines; eauto. }
  assert (Hedge : forallb
      (fun x => fst (count_flow_edge_ok_size cg fg (flow_size fg) (count_array_get nodes) (count_array_get edges) x, 1%nat))
      (count_edges cg) =
    forallb (count_flow_edge_ok cg fg (count_flow_project projection) (flow_edge_at fg)) (count_edges cg)).
  { apply count_forallb_ext; intro edge; cbn [fst]. eapply count_flow_edge_array_refines; eauto. }
  rewrite Hentry, Hedge in H; exact H.
Qed.

Definition count_flow_visits (cg : count_graph) : nat :=
  (count_nodes cg + List.length (count_entries cg) + List.length (count_edges cg))%nat.
Theorem check_count_flow_indexed_with_work_visit_bound cg fg projection :
  (snd (check_count_flow_indexed_with_work cg fg projection) <= count_flow_visits cg)%nat.
Proof.
  unfold check_count_flow_indexed_with_work.
  destruct (count_flow_shape_ok cg fg projection) eqn:Hshape; [|cbn; lia].
  destruct (count_array_of_list 0%nat projection) as [nodes|]; [|cbn; lia].
  destruct (count_array_of_list (FlowEdge 0%nat 0%nat 0%Z 0%Z) (flow_edges fg)) as [edges|]; [|cbn; lia].
  cbn [snd]; rewrite !count_scan_with_work_uniform with (width := 1%nat) by (intros; reflexivity).
  destruct (count_flow_shape_checked _ _ _ Hshape) as [Hlen _].
  unfold count_flow_visits; lia.
Qed.
Theorem check_count_flow_indexed_with_work_exact_visits cg fg projection :
  fst (check_count_flow_indexed_with_work cg fg projection) = true ->
  snd (check_count_flow_indexed_with_work cg fg projection) = count_flow_visits cg.
Proof.
  unfold check_count_flow_indexed_with_work.
  destruct (count_flow_shape_ok cg fg projection) eqn:Hshape; [|discriminate].
  destruct (count_array_of_list 0%nat projection) as [nodes|]; [|discriminate].
  destruct (count_array_of_list (FlowEdge 0%nat 0%nat 0%Z 0%Z) (flow_edges fg)) as [edges|]; [|discriminate].
  intro H; cbn [snd]; rewrite !count_scan_with_work_uniform with (width := 1%nat) by (intros; reflexivity).
  destruct (count_flow_shape_checked _ _ _ Hshape) as [Hlen _].
  unfold count_flow_visits; lia.
Qed.

Theorem checked_count_flow_indexed_completed_bound cg cw fg fw projection node c steps :
  check_count_indexed cg cw = true -> check_count_flow_indexed cg fg projection = true -> check_flow_indexed fg fw = true ->
  count_flow_capacities cg cw fg -> count_prefix cg node c steps ->
  count_flow_project projection node = flow_exit fg -> count_flow_charge fg c <= flow_claimed fw.
Proof.
  intros Hcount Hprojection Hflow [Hdimensions Hcaps] Hprefix Hexit.
  apply check_count_indexed_refines in Hcount.
  apply check_count_flow_indexed_refines in Hprojection.
  destruct (checked_count_prefix_projects _ _ _ Hprojection _ _ _ Hprefix)
    as [fc [charge [Hp [Hcounts Hcharge]]]].
  rewrite Hexit in Hp; rewrite <- Hcharge.
  eapply checked_flow_indexed_bounds_completed_path; [exact Hflow|exact Hp|].
  intros i Hi; rewrite Hcounts, <- Hcaps by exact Hi.
  rewrite <- Zle_Qle; apply (checked_prefix_bound _ _ Hcount _ _ _ Hprefix); lia.
Qed.
