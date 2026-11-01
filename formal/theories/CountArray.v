(* BSD-3-Clause; see formal/LICENSE.
   Indexed implementation of traversal-count and epsilon-rank checking.
   Arrays are immutable inputs. The list views below occur only in proofs;
   executable checks never construct them or perform list-index searches.
   Primitive-array/uint63 runtime specifications remain explicit trust
   dependencies when list-to-array construction is used. *)
From Stdlib Require Import Lists.List ZArith Bool Lia PArray Uint63.
From WcetProof Require Import Count.
Import ListNotations.
Universe count_array_universe.
Constraint count_array_universe = get_set_same.u0.
Constraint count_array_universe = get_set_other.u0.
Constraint count_array_universe = length_set.u0.
Open Scope Z_scope.

Definition count_array_index (i : nat) : Uint63.int := Uint63.of_Z (Z.of_nat i).
Definition count_array_length {A} (a : PArray.array@{count_array_universe} A) : nat :=
  Z.to_nat (Uint63.to_Z (PArray.length a)).
Definition count_array_get {A} (a : PArray.array@{count_array_universe} A) (i : nat) : A :=
  PArray.get a (count_array_index i).
Definition count_array_dimension_ok (n : nat) : bool :=
  Z.ltb (Z.of_nat n) Uint63.wB.

(* A specification view, intentionally absent from the execution path. *)
Definition count_array_list {A} (a : PArray.array@{count_array_universe} A) : list A :=
  map (count_array_get a) (seq 0 (count_array_length a)).

Lemma count_tabulate_nth A (f : nat -> A) n i default :
  (i < n)%nat -> nth i (map f (seq 0 n)) default = f i.
Proof.
  intros Hi. rewrite (@nth_indep A (map f (seq 0 n)) i default (f 0%nat)) by
    (rewrite length_map, length_seq; exact Hi).
  rewrite map_nth, seq_nth by exact Hi. reflexivity.
Qed.

Lemma count_array_list_length A (a : PArray.array@{count_array_universe} A) :
  List.length (count_array_list a) = count_array_length a.
Proof. unfold count_array_list; rewrite length_map, length_seq; reflexivity. Qed.

Lemma count_array_list_nth A (a : PArray.array@{count_array_universe} A) i default :
  (i < count_array_length a)%nat ->
  nth i (count_array_list a) default = count_array_get a i.
Proof. apply count_tabulate_nth. Qed.

Record count_array_witness := CountArrayWitness {
  count_array_rows : PArray.array@{count_array_universe} (PArray.array@{count_array_universe} Z);
  count_array_upper : PArray.array@{count_array_universe} Z
}.

Definition count_array_row (w : count_array_witness) (v d : nat) : Z :=
  count_array_get (count_array_get (count_array_rows w) v) d.
Definition count_array_bound (w : count_array_witness) (d : nat) : Z :=
  count_array_get (count_array_upper w) d.

Definition count_array_witness_list (w : count_array_witness) : count_witness :=
  CountWitness
    (map (fun v => count_array_list (count_array_get (count_array_rows w) v))
      (seq 0 (count_array_length (count_array_rows w))))
    (count_array_list (count_array_upper w)).

Definition count_array_shape_ok (g : count_graph) (w : count_array_witness) : bool :=
  if count_array_dimension_ok (count_nodes g) &&
     count_array_dimension_ok (count_dimensions g) then
    if Nat.eqb (count_array_length (count_array_rows w)) (count_nodes g) &&
       Nat.eqb (count_array_length (count_array_upper w)) (count_dimensions g) then
      forallb (fun v => Nat.eqb
        (count_array_length (count_array_get (count_array_rows w) v))
        (count_dimensions g)) (seq 0 (count_nodes g))
    else false
  else false.

Definition count_array_rows_ok (g : count_graph) (w : count_array_witness) : bool :=
  forallb (fun d => Z.leb 0 (count_array_bound w d)) (seq 0 (count_dimensions g)) &&
  forallb (fun v => forallb (fun d =>
    Z.leb 0 (count_array_row w v d) &&
    Z.leb (count_array_row w v d) (count_array_bound w d))
    (seq 0 (count_dimensions g))) (seq 0 (count_nodes g)).

Definition count_array_transfers_ok (g : count_graph) (w : count_array_witness) : bool :=
  forallb (fun e => forallb (fun d =>
    Z.leb (count_array_row w (count_source e) d + count_increment e d)
      (count_array_row w (count_target e) d))
    (seq 0 (count_dimensions g))) (count_edges g).

Definition check_count_array (g : count_graph) (w : count_array_witness) : bool :=
  if count_graph_ok g && count_array_shape_ok g w
  then count_array_rows_ok g w && count_array_transfers_ok g w
  else false.

Lemma count_array_shape_components g w : count_array_shape_ok g w = true ->
  count_array_length (count_array_rows w) = count_nodes g /\
  count_array_length (count_array_upper w) = count_dimensions g /\
  forall v, (v < count_nodes g)%nat ->
    count_array_length (count_array_get (count_array_rows w) v) = count_dimensions g.
Proof.
  unfold count_array_shape_ok.
  destruct (count_array_dimension_ok (count_nodes g) &&
    count_array_dimension_ok (count_dimensions g)); [|discriminate].
  destruct (Nat.eqb (count_array_length (count_array_rows w)) (count_nodes g) &&
    Nat.eqb (count_array_length (count_array_upper w)) (count_dimensions g))
    eqn:Hshape; [|discriminate].
  apply andb_true_iff in Hshape as [Hv Hd]. intros Hrows.
  apply Nat.eqb_eq in Hv; apply Nat.eqb_eq in Hd.
  split; [assumption|split; [assumption|]].
  intros v Hvalid. apply forallb_forall with (x := v) in Hrows;
    [now apply Nat.eqb_eq in Hrows|apply in_seq; lia].
Qed.

Lemma count_array_row_view g w v d : count_array_shape_ok g w = true ->
  (v < count_nodes g)%nat -> (d < count_dimensions g)%nat ->
  count_row (count_array_witness_list w) v d = count_array_row w v d.
Proof.
  intros Hshape Hv Hd.
  destruct (count_array_shape_components _ _ Hshape) as [Hn [Hdim Hrows]].
  unfold count_row, count_array_witness_list; simpl.
  rewrite count_tabulate_nth by (rewrite Hn; exact Hv).
  apply count_array_list_nth. rewrite Hrows by exact Hv; exact Hd.
Qed.

Lemma count_array_bound_view g w d : count_array_shape_ok g w = true ->
  (d < count_dimensions g)%nat ->
  count_bound (count_array_witness_list w) d = count_array_bound w d.
Proof.
  intros Hshape Hd.
  destruct (count_array_shape_components _ _ Hshape) as [Hn [Hdim Hrows]].
  unfold count_bound, count_array_witness_list; simpl.
  apply count_array_list_nth. rewrite Hdim; exact Hd.
Qed.

Lemma count_array_shape_refines g w : count_array_shape_ok g w = true ->
  count_shape_ok g (count_array_witness_list w) = true.
Proof.
  intros Hshape.
  destruct (count_array_shape_components _ _ Hshape) as [Hn [Hdim Hrows]].
  unfold count_shape_ok, count_array_witness_list; simpl.
  rewrite length_map, length_seq, count_array_list_length, Hn, Hdim, !Nat.eqb_refl.
  simpl. apply forallb_forall. intros row Hin.
  apply in_map_iff in Hin as [v [<- Hv]]. apply in_seq in Hv.
  rewrite count_array_list_length, Hrows by lia. apply Nat.eqb_refl.
Qed.

Lemma count_array_rows_refine g w : count_array_shape_ok g w = true ->
  count_array_rows_ok g w = true -> count_rows_ok g (count_array_witness_list w) = true.
Proof.
  intros Hshape Hrows. unfold count_array_rows_ok in Hrows.
  apply andb_true_iff in Hrows as [Hb Hr].
  unfold count_rows_ok. apply andb_true_iff. split.
  - apply forallb_forall. intros d Hd. apply in_seq in Hd.
    rewrite (count_array_bound_view g w d Hshape) by lia.
    apply forallb_forall with (x := d) in Hb; [exact Hb|apply in_seq; lia].
  - apply forallb_forall. intros v Hv. apply in_seq in Hv.
    apply forallb_forall. intros d Hd. apply in_seq in Hd.
    rewrite (count_array_row_view g w v d Hshape) by lia.
    rewrite (count_array_bound_view g w d Hshape) by lia.
    apply forallb_forall with (x := v) in Hr; [|apply in_seq; lia].
    apply forallb_forall with (x := d) in Hr; [exact Hr|apply in_seq; lia].
Qed.

Lemma count_array_transfers_refine g w : count_graph_ok g = true ->
  count_array_shape_ok g w = true -> count_array_transfers_ok g w = true ->
  count_transfers_ok g (count_array_witness_list w) = true.
Proof.
  intros Hg Hshape Htrans. unfold count_transfers_ok.
  apply forallb_forall. intros e He.
  apply forallb_forall. intros d Hd. apply in_seq in Hd.
  destruct (count_edge_valid _ _ Hg He) as [Hs Ht].
  rewrite (count_array_row_view g w (count_source e) d Hshape) by lia.
  rewrite (count_array_row_view g w (count_target e) d Hshape) by lia.
  unfold count_array_transfers_ok in Htrans.
  apply forallb_forall with (x := e) in Htrans; [|exact He].
  apply forallb_forall with (x := d) in Htrans; [exact Htrans|apply in_seq; lia].
Qed.

Theorem check_count_array_refines g w : check_count_array g w = true ->
  check_count g (count_array_witness_list w) = true.
Proof.
  unfold check_count_array.
  destruct (count_graph_ok g && count_array_shape_ok g w) eqn:Hguard; [|discriminate].
  apply andb_true_iff in Hguard as [Hg Hshape].
  intros Hbody. apply andb_true_iff in Hbody as [Hrows Htrans].
  unfold check_count; repeat rewrite andb_true_iff.
  split; [split; [split|]|]; auto using count_array_shape_refines,
    count_array_rows_refine, count_array_transfers_refine.
Qed.

Definition check_epsilon_rank_array (g : count_graph) (ranks : PArray.array@{count_array_universe} nat) : bool :=
  if count_graph_ok g && count_array_dimension_ok (count_nodes g) &&
     Nat.eqb (count_array_length ranks) (count_nodes g)
  then forallb (fun e => match count_dimension e with
    | None => Nat.ltb (count_array_get ranks (count_target e))
        (count_array_get ranks (count_source e))
    | Some _ => true
    end) (count_edges g)
  else false.

Theorem check_epsilon_rank_array_refines g ranks :
  check_epsilon_rank_array g ranks = true ->
  check_epsilon_rank g (count_array_list ranks) = true.
Proof.
  unfold check_epsilon_rank_array.
  destruct (count_graph_ok g && count_array_dimension_ok (count_nodes g) &&
    Nat.eqb (count_array_length ranks) (count_nodes g)) eqn:Hguard; [|discriminate].
  repeat rewrite andb_true_iff in Hguard.
  destruct Hguard as [[Hg Hdim] Hlen]. apply Nat.eqb_eq in Hlen.
  intros Hedges. unfold check_epsilon_rank.
  rewrite count_array_list_length, Hlen, Nat.eqb_refl. simpl.
  apply forallb_forall. intros e He.
  destruct (count_edge_valid _ _ Hg He) as [Hs Ht].
  apply forallb_forall with (x := e) in Hedges; [|exact He].
  destruct (count_dimension e); [exact Hedges|].
  unfold count_rank. rewrite !count_array_list_nth by (rewrite Hlen; assumption).
  exact Hedges.
Qed.

Theorem checked_array_prefix_bound g w : check_count_array g w = true ->
  forall v c steps, count_prefix g v c steps ->
  forall d, (d < count_dimensions g)%nat -> c d <= count_array_bound w d.
Proof.
  intros Hcheck v c steps Hp d Hd.
  pose proof (check_count_array_refines _ _ Hcheck) as Href.
  pose proof (checked_prefix_bound _ _ Href _ _ _ Hp _ Hd) as Hbound.
  assert (Hshape : count_array_shape_ok g w = true).
  { unfold check_count_array in Hcheck.
    destruct (count_graph_ok g && count_array_shape_ok g w) eqn:Hguard;
      [apply andb_true_iff in Hguard; tauto|discriminate]. }
  rewrite (count_array_bound_view g w d Hshape Hd) in Hbound. exact Hbound.
Qed.

Theorem checked_array_no_arbitrarily_long_prefix g w ranks :
  check_count_array g w = true -> check_epsilon_rank_array g ranks = true ->
  ~ (forall steps, exists v c, count_prefix g v c steps).
Proof.
  intros Hcount Hrank.
  eapply (checked_no_arbitrarily_long_prefix g (count_array_witness_list w)
    (count_array_list ranks)); auto using check_count_array_refines,
      check_epsilon_rank_array_refines.
Qed.

(* Counts of explicit matrix/edge obligations, excluding arithmetic/index
   conversion costs. No list-index traversal occurs in these obligations. *)
Definition count_array_obligations (g : count_graph) : nat :=
  (count_dimensions g + count_nodes g * count_dimensions g +
    List.length (count_edges g) * count_dimensions g)%nat.

Theorem count_array_obligations_linear g :
  count_array_obligations g =
    (count_dimensions g * (1 + count_nodes g + List.length (count_edges g)))%nat.
Proof. unfold count_array_obligations; nia. Qed.

(* Bounded list-to-array decoding, shared with other extracted components.
   The allocation length is checked before filling; truncation and uint63
   wraparound cannot silently change the mathematical list. *)
Lemma count_array_index_exact i : (Z.of_nat i < Uint63.wB)%Z ->
  Uint63.to_Z (count_array_index i) = Z.of_nat i.
Proof.
  intros Hi. unfold count_array_index. rewrite Uint63.of_Z_spec.
  apply Z.mod_small; lia.
Qed.

Lemma count_array_index_injective i j :
  (Z.of_nat i < Uint63.wB)%Z -> (Z.of_nat j < Uint63.wB)%Z ->
  count_array_index i = count_array_index j -> i = j.
Proof.
  intros Hi Hj Heq. apply (f_equal Uint63.to_Z) in Heq.
  rewrite !count_array_index_exact in Heq by assumption; lia.
Qed.

Lemma count_array_in_bounds A (a : PArray.array@{count_array_universe} A) i :
  (i < count_array_length a)%nat ->
  Uint63.ltb (count_array_index i) (PArray.length a) = true.
Proof.
  intros Hi. apply Uint63.ltb_spec.
  pose proof (Uint63.to_Z_bounded (PArray.length a)) as [Hlo Hhi].
  unfold count_array_length in Hi. apply Nat2Z.inj_lt in Hi.
  rewrite Z2Nat.id in Hi by lia.
  rewrite count_array_index_exact by lia; lia.
Qed.

Definition count_array_set {A} (a : PArray.array@{count_array_universe} A) i x :=
  PArray.set a (count_array_index i) x.

Lemma count_array_set_length A (a : PArray.array@{count_array_universe} A) i x :
  count_array_length (count_array_set a i x) = count_array_length a.
Proof. unfold count_array_length, count_array_set. rewrite PArray.length_set. reflexivity. Qed.

Lemma count_array_get_set_same A (a : PArray.array@{count_array_universe} A) i x :
  (i < count_array_length a)%nat -> count_array_get (count_array_set a i x) i = x.
Proof.
  intros Hi. unfold count_array_get, count_array_set.
  apply PArray.get_set_same. apply count_array_in_bounds; assumption.
Qed.

Lemma count_array_get_set_other A (a : PArray.array@{count_array_universe} A) i j x :
  (i < count_array_length a)%nat -> (j < count_array_length a)%nat -> i <> j ->
  count_array_get (count_array_set a i x) j = count_array_get a j.
Proof.
  intros Hi Hj Hneq. unfold count_array_get, count_array_set.
  apply PArray.get_set_other. intros Heq. apply Hneq.
  apply count_array_index_injective in Heq; [exact Heq| |].
  all: pose proof (Uint63.to_Z_bounded (PArray.length a));
    unfold count_array_length in *; apply Nat2Z.inj_lt in Hi;
    apply Nat2Z.inj_lt in Hj; rewrite Z2Nat.id in * by lia; lia.
Qed.

Fixpoint count_array_fill {A} (xs : list A) (index : nat)
    (a : PArray.array@{count_array_universe} A) : PArray.array@{count_array_universe} A :=
  match xs with
  | [] => a
  | x :: rest => count_array_fill rest (S index) (count_array_set a index x)
  end.

Lemma count_array_fill_length A (xs : list A) index a :
  count_array_length (count_array_fill xs index a) = count_array_length a.
Proof.
  revert index a; induction xs; intros; simpl; [reflexivity|].
  rewrite IHxs, count_array_set_length; reflexivity.
Qed.

Lemma count_array_fill_before A (xs : list A) index a j :
  (index + List.length xs <= count_array_length a)%nat -> (j < index)%nat ->
  count_array_get (count_array_fill xs index a) j = count_array_get a j.
Proof.
  revert index a j. induction xs as [|x rest IH]; intros index a j Hcapacity Hj;
    simpl in *; [reflexivity|].
  rewrite IH by (rewrite ?count_array_set_length; lia).
  apply count_array_get_set_other; lia.
Qed.

Lemma count_array_fill_nth A (xs : list A) index a j default :
  (index + List.length xs <= count_array_length a)%nat ->
  (j < List.length xs)%nat ->
  count_array_get (count_array_fill xs index a) (index + j)%nat = nth j xs default.
Proof.
  revert index a j. induction xs as [|x rest IH]; intros index a [|j] Hcapacity Hj;
    simpl in *; try lia.
  - replace (index + 0)%nat with index by lia.
    rewrite count_array_fill_before by (rewrite ?count_array_set_length; lia).
    apply count_array_get_set_same; lia.
  - replace (index + S j)%nat with (S index + j)%nat by lia.
    apply IH; [rewrite count_array_set_length|]; lia.
Qed.

Definition count_array_of_list {A} (default : A) (xs : list A) :
    option (PArray.array@{count_array_universe} A) :=
  if count_array_dimension_ok (List.length xs) then
    let a := PArray.make (count_array_index (List.length xs)) default in
    if Nat.eqb (count_array_length a) (List.length xs)
    then Some (count_array_fill xs 0 a) else None
  else None.

Theorem count_array_of_list_length A (default : A) xs a :
  count_array_of_list default xs = Some a -> count_array_length a = List.length xs.
Proof.
  unfold count_array_of_list. destruct (count_array_dimension_ok (List.length xs));
    [|discriminate].
  destruct (Nat.eqb _ _) eqn:Hlen; [|discriminate].
  intros Heq. inversion Heq; subst. rewrite count_array_fill_length.
  now apply Nat.eqb_eq in Hlen.
Qed.

Theorem count_array_of_list_get A (default : A) xs a :
  count_array_of_list default xs = Some a ->
  forall i, (i < List.length xs)%nat -> count_array_get a i = nth i xs default.
Proof.
  unfold count_array_of_list. destruct (count_array_dimension_ok (List.length xs));
    [|discriminate].
  destruct (Nat.eqb _ _) eqn:Hlen; [|discriminate]. apply Nat.eqb_eq in Hlen.
  intros Heq. inversion Heq; subst. intros i Hi.
  change i with (0 + i)%nat at 1. apply count_array_fill_nth; lia.
Qed.

Theorem count_array_of_list_view A (default : A) xs a :
  count_array_of_list default xs = Some a -> count_array_list a = xs.
Proof.
  intros Hconvert. apply nth_ext with (d := default) (d' := default).
  - rewrite count_array_list_length. eapply count_array_of_list_length; eauto.
  - intros n Hn. rewrite count_array_list_length in Hn.
    rewrite count_array_list_nth by exact Hn.
    eapply count_array_of_list_get; [exact Hconvert|].
    rewrite <- (count_array_of_list_length _ _ _ _ Hconvert). exact Hn.
Qed.

Fixpoint count_array_convert_rows (rows : list (list Z)) :
    option (list (PArray.array@{count_array_universe} Z)) :=
  match rows with
  | [] => Some []
  | row :: rest =>
      match count_array_of_list 0 row, count_array_convert_rows rest with
      | Some a, Some arrays => Some (a :: arrays)
      | _, _ => None
      end
  end.

Lemma count_array_convert_rows_view rows arrays :
  count_array_convert_rows rows = Some arrays ->
  map count_array_list arrays = rows.
Proof.
  revert arrays. induction rows as [|row rest IH]; intros arrays Hconvert; simpl in Hconvert.
  - inversion Hconvert; reflexivity.
  - destruct (count_array_of_list 0 row) as [a|] eqn:Hrow; [|discriminate].
    destruct (count_array_convert_rows rest) as [tail|] eqn:Hrest; [|discriminate].
    inversion Hconvert; subst. simpl.
    rewrite (count_array_of_list_view _ _ _ _ Hrow).
    f_equal. apply IH; reflexivity.
Qed.

Definition count_array_witness_of_list (w : count_witness) : option count_array_witness :=
  match count_array_convert_rows (count_rows w) with
  | None => None
  | Some rows =>
      match count_array_of_list (PArray.make (count_array_index 0) 0) rows,
            count_array_of_list 0 (count_upper w) with
      | Some rowArray, Some upperArray => Some (CountArrayWitness rowArray upperArray)
      | _, _ => None
      end
  end.

Theorem count_array_witness_of_list_view w a :
  count_array_witness_of_list w = Some a -> count_array_witness_list a = w.
Proof.
  unfold count_array_witness_of_list.
  destruct (count_array_convert_rows (count_rows w)) as [rows|] eqn:Hrows; [|discriminate].
  destruct (count_array_of_list (PArray.make (count_array_index 0) 0) rows)
    as [rowArray|] eqn:Harray; [|discriminate].
  destruct (count_array_of_list 0 (count_upper w)) as [upperArray|] eqn:Hupper;
    [|discriminate].
  intros Heq; inversion Heq; subst; clear Heq.
  pose proof (count_array_of_list_view _ _ _ _ Harray) as HrowView.
  pose proof (count_array_of_list_view _ _ _ _ Hupper) as HupperView.
  pose proof (count_array_convert_rows_view _ _ Hrows) as HrowsView.
  unfold count_array_witness_list; simpl.
  assert (Hnested :
    map (fun v => count_array_list (count_array_get rowArray v))
      (seq 0 (count_array_length rowArray)) = count_rows w).
  { rewrite <- HrowsView, <- HrowView. unfold count_array_list.
    rewrite map_map. reflexivity. }
  rewrite Hnested, HupperView. destruct w; reflexivity.
Qed.

Definition check_count_indexed (g : count_graph) (w : count_witness) : bool :=
  match count_array_witness_of_list w with
  | Some a => check_count_array g a
  | None => false
  end.

Theorem check_count_indexed_refines g w :
  check_count_indexed g w = true -> check_count g w = true.
Proof.
  unfold check_count_indexed.
  destruct (count_array_witness_of_list w) as [a|] eqn:Hconvert; [|discriminate].
  intros Hcheck. apply check_count_array_refines in Hcheck.
  rewrite (count_array_witness_of_list_view _ _ Hconvert) in Hcheck. exact Hcheck.
Qed.

Definition check_epsilon_rank_indexed (g : count_graph) (ranks : list nat) : bool :=
  match count_array_of_list 0%nat ranks with
  | Some a => check_epsilon_rank_array g a
  | None => false
  end.

Theorem check_epsilon_rank_indexed_refines g ranks :
  check_epsilon_rank_indexed g ranks = true -> check_epsilon_rank g ranks = true.
Proof.
  unfold check_epsilon_rank_indexed.
  destruct (count_array_of_list 0%nat ranks) as [a|] eqn:Hconvert; [|discriminate].
  intros Hcheck. apply check_epsilon_rank_array_refines in Hcheck.
  rewrite (count_array_of_list_view _ _ _ _ Hconvert) in Hcheck. exact Hcheck.
Qed.

(* Executable instrumentation counts visits, rather than inferring work from
   a certificate's claimed bound. Arithmetic and index conversion costs are
   separate. Shape/graph scans and one-time decoding are additional linear
   terms in the input size. *)
Fixpoint count_scan_with_work {A} (f : A -> bool * nat) (xs : list A) : bool * nat :=
  match xs with
  | [] => (true, 0%nat)
  | x :: rest =>
      let here := f x in
      let later := count_scan_with_work f rest in
      (fst here && fst later, (snd here + snd later)%nat)
  end.

Lemma count_scan_with_work_boolean A (f : A -> bool * nat) xs :
  fst (count_scan_with_work f xs) = forallb (fun x => fst (f x)) xs.
Proof. induction xs; simpl; [reflexivity|]. rewrite IHxs; reflexivity. Qed.

Lemma count_forallb_ext A (f g : A -> bool) xs :
  (forall x, f x = g x) -> forallb f xs = forallb g xs.
Proof. intros H. induction xs; simpl; [reflexivity|]. rewrite H, IHxs; reflexivity. Qed.

Lemma count_scan_with_work_uniform A (f : A -> bool * nat) xs width :
  (forall x, In x xs -> snd (f x) = width) ->
  snd (count_scan_with_work f xs) = (List.length xs * width)%nat.
Proof.
  induction xs as [|x rest IH]; intros Hwidth; simpl; [reflexivity|].
  rewrite (Hwidth x ltac:(simpl; auto)), IH by (intros; apply Hwidth; simpl; auto).
  lia.
Qed.

Definition count_array_rows_with_work g w : bool * nat :=
  let bounds := count_scan_with_work
    (fun d => (Z.leb 0 (count_array_bound w d), 1%nat))
    (seq 0 (count_dimensions g)) in
  let rows := count_scan_with_work (fun v => count_scan_with_work
    (fun d => (Z.leb 0 (count_array_row w v d) &&
      Z.leb (count_array_row w v d) (count_array_bound w d), 1%nat))
    (seq 0 (count_dimensions g))) (seq 0 (count_nodes g)) in
  (fst bounds && fst rows, (snd bounds + snd rows)%nat).

Definition count_array_transfers_with_work g w : bool * nat :=
  count_scan_with_work (fun e => count_scan_with_work
    (fun d => (Z.leb (count_array_row w (count_source e) d + count_increment e d)
      (count_array_row w (count_target e) d), 1%nat))
    (seq 0 (count_dimensions g))) (count_edges g).

Lemma count_array_rows_with_work_boolean g w :
  fst (count_array_rows_with_work g w) = count_array_rows_ok g w.
Proof.
  unfold count_array_rows_with_work, count_array_rows_ok; simpl.
  rewrite !count_scan_with_work_boolean. f_equal.
  apply count_forallb_ext. intros v. apply count_scan_with_work_boolean.
Qed.

Lemma count_array_transfers_with_work_boolean g w :
  fst (count_array_transfers_with_work g w) = count_array_transfers_ok g w.
Proof.
  unfold count_array_transfers_with_work, count_array_transfers_ok.
  rewrite count_scan_with_work_boolean.
  apply count_forallb_ext. intros e. apply count_scan_with_work_boolean.
Qed.

Lemma count_array_rows_with_work_visits g w :
  snd (count_array_rows_with_work g w) =
    (count_dimensions g + count_nodes g * count_dimensions g)%nat.
Proof.
  unfold count_array_rows_with_work; simpl.
  rewrite (count_scan_with_work_uniform _ _ _ 1%nat) by reflexivity.
  rewrite (count_scan_with_work_uniform _ _ _ (count_dimensions g)).
  - rewrite !length_seq; lia.
  - intros v Hv. rewrite (count_scan_with_work_uniform _ _ _ 1%nat) by reflexivity.
    rewrite length_seq; lia.
Qed.

Lemma count_array_transfers_with_work_visits g w :
  snd (count_array_transfers_with_work g w) =
    (List.length (count_edges g) * count_dimensions g)%nat.
Proof.
  unfold count_array_transfers_with_work.
  apply count_scan_with_work_uniform. intros e He.
  rewrite (count_scan_with_work_uniform _ _ _ 1%nat) by reflexivity.
  rewrite length_seq; lia.
Qed.

Definition check_count_array_with_work g w : bool * nat :=
  if count_graph_ok g && count_array_shape_ok g w then
    let rows := count_array_rows_with_work g w in
    let transfers := count_array_transfers_with_work g w in
    (fst rows && fst transfers, (snd rows + snd transfers)%nat)
  else (false, 0%nat).

Theorem check_count_array_with_work_refines g w :
  fst (check_count_array_with_work g w) = check_count_array g w.
Proof.
  unfold check_count_array_with_work, check_count_array.
  destruct (count_graph_ok g && count_array_shape_ok g w); [|reflexivity].
  change (fst (count_array_rows_with_work g w) &&
    fst (count_array_transfers_with_work g w) =
    count_array_rows_ok g w && count_array_transfers_ok g w).
  rewrite count_array_rows_with_work_boolean, count_array_transfers_with_work_boolean.
  reflexivity.
Qed.

Theorem check_count_array_with_work_exact_visits g w :
  count_graph_ok g = true -> count_array_shape_ok g w = true ->
  snd (check_count_array_with_work g w) = count_array_obligations g.
Proof.
  intros Hg Hshape. unfold check_count_array_with_work.
  rewrite Hg, Hshape.
  change ((snd (count_array_rows_with_work g w) +
    snd (count_array_transfers_with_work g w))%nat = count_array_obligations g).
  rewrite count_array_rows_with_work_visits, count_array_transfers_with_work_visits.
  reflexivity.
Qed.

Theorem check_count_array_with_work_visit_bound g w :
  (snd (check_count_array_with_work g w) <= count_array_obligations g)%nat.
Proof.
  unfold check_count_array_with_work.
  destruct (count_graph_ok g && count_array_shape_ok g w); [|simpl; lia].
  change ((snd (count_array_rows_with_work g w) +
    snd (count_array_transfers_with_work g w) <= count_array_obligations g)%nat).
  rewrite count_array_rows_with_work_visits, count_array_transfers_with_work_visits.
  unfold count_array_obligations; lia.
Qed.

Definition check_count_indexed_with_work g w : bool * nat :=
  match count_array_witness_of_list w with
  | Some a => check_count_array_with_work g a
  | None => (false, 0%nat)
  end.

Theorem check_count_indexed_with_work_refines g w :
  fst (check_count_indexed_with_work g w) = check_count_indexed g w.
Proof.
  unfold check_count_indexed_with_work, check_count_indexed.
  destruct (count_array_witness_of_list w); [apply check_count_array_with_work_refines|reflexivity].
Qed.

Theorem check_count_indexed_with_work_visit_bound g w :
  (snd (check_count_indexed_with_work g w) <= count_array_obligations g)%nat.
Proof.
  unfold check_count_indexed_with_work.
  destruct (count_array_witness_of_list w); [apply check_count_array_with_work_visit_bound|simpl; lia].
Qed.

Definition check_epsilon_rank_array_with_work g ranks : bool * nat :=
  if count_graph_ok g && count_array_dimension_ok (count_nodes g) &&
     Nat.eqb (count_array_length ranks) (count_nodes g)
  then count_scan_with_work (fun e => (match count_dimension e with
    | None => Nat.ltb (count_array_get ranks (count_target e))
        (count_array_get ranks (count_source e))
    | Some _ => true
    end, 1%nat)) (count_edges g)
  else (false, 0%nat).

Theorem check_epsilon_rank_array_with_work_refines g ranks :
  fst (check_epsilon_rank_array_with_work g ranks) = check_epsilon_rank_array g ranks.
Proof.
  unfold check_epsilon_rank_array_with_work, check_epsilon_rank_array.
  destruct (count_graph_ok g && count_array_dimension_ok (count_nodes g) &&
    Nat.eqb (count_array_length ranks) (count_nodes g)); [|reflexivity].
  apply count_scan_with_work_boolean.
Qed.

Theorem check_epsilon_rank_array_with_work_visit_bound g ranks :
  (snd (check_epsilon_rank_array_with_work g ranks) <= List.length (count_edges g))%nat.
Proof.
  unfold check_epsilon_rank_array_with_work.
  destruct (count_graph_ok g && count_array_dimension_ok (count_nodes g) &&
    Nat.eqb (count_array_length ranks) (count_nodes g)); [|simpl; lia].
  rewrite (count_scan_with_work_uniform _ _ _ 1%nat) by reflexivity. lia.
Qed.

Definition check_epsilon_rank_indexed_with_work g ranks : bool * nat :=
  match count_array_of_list 0%nat ranks with
  | Some a => check_epsilon_rank_array_with_work g a
  | None => (false, 0%nat)
  end.

Theorem check_epsilon_rank_indexed_with_work_refines g ranks :
  fst (check_epsilon_rank_indexed_with_work g ranks) = check_epsilon_rank_indexed g ranks.
Proof.
  unfold check_epsilon_rank_indexed_with_work, check_epsilon_rank_indexed.
  destruct (count_array_of_list 0%nat ranks); [apply check_epsilon_rank_array_with_work_refines|reflexivity].
Qed.

Theorem check_epsilon_rank_indexed_with_work_visit_bound g ranks :
  (snd (check_epsilon_rank_indexed_with_work g ranks) <= List.length (count_edges g))%nat.
Proof.
  unfold check_epsilon_rank_indexed_with_work.
  destruct (count_array_of_list 0%nat ranks); [apply check_epsilon_rank_array_with_work_visit_bound|simpl; lia].
Qed.
