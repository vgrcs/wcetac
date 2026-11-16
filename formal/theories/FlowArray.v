(* BSD-3-Clause; see formal/LICENSE.
   Primitive-array implementation of the sparse edge scan.  Its soundness
   depends on Rocq's documented primitive array / uint63 specifications,
   which are explicitly present in Print Assumptions output. *)
From Stdlib Require Import Lists.List ZArith QArith Qring Bool Lia Lra Psatz PArray Uint63.
From WcetProof Require Import Flow CountArray ArrayConstructionWork FlowShapeWork.
Import ListNotations.
Universe flow_array_universe.
Constraint flow_array_universe = get_make.u0.
Constraint flow_array_universe = get_set_same.u0.
Constraint flow_array_universe = get_set_other.u0.
Constraint flow_array_universe = length_set.u0.
Open Scope Q_scope.

Definition flow_array_index (i : nat) : Uint63.int := Uint63.of_Z (Z.of_nat i).
Definition flow_array_length {A} (a : PArray.array@{flow_array_universe} A) : nat :=
  Z.to_nat (Uint63.to_Z (PArray.length a)).
Definition flow_array_get {A} (a : PArray.array@{flow_array_universe} A) (i : nat) : A :=
  PArray.get a (flow_array_index i).

Lemma flow_array_make_get {A} n (q : A) v :
  flow_array_get (PArray.make (flow_array_index n) q) v = q.
Proof. unfold flow_array_get; apply PArray.get_make. Qed.

Lemma flow_array_index_exact i : (Z.of_nat i < Uint63.wB)%Z ->
  Uint63.to_Z (flow_array_index i) = Z.of_nat i.
Proof.
  intro Hi; unfold flow_array_index; rewrite Uint63.of_Z_spec.
  apply Z.mod_small; lia.
Qed.
Lemma flow_array_in_bounds A (a : PArray.array@{flow_array_universe} A) i :
  (i < flow_array_length a)%nat ->
  Uint63.ltb (flow_array_index i) (PArray.length a) = true.
Proof.
  intro Hi; apply Uint63.ltb_spec.
  pose proof (Uint63.to_Z_bounded (PArray.length a)) as [Hlo Hhi].
  unfold flow_array_length in Hi; apply Nat2Z.inj_lt in Hi.
  rewrite Z2Nat.id in Hi by lia.
  rewrite flow_array_index_exact by lia; lia.
Qed.
Lemma flow_array_index_injective i j :
  (Z.of_nat i < Uint63.wB)%Z -> (Z.of_nat j < Uint63.wB)%Z ->
  flow_array_index i = flow_array_index j -> i = j.
Proof.
  intros Hi Hj Heq; apply (f_equal Uint63.to_Z) in Heq.
  rewrite !flow_array_index_exact in Heq by assumption; lia.
Qed.

Record flow_array_witness := FlowArrayWitness {
  flow_array_columns : PArray.array@{flow_array_universe} Uint63.int;
  flow_array_primal : PArray.array@{flow_array_universe} Q;
  flow_array_potential : PArray.array@{flow_array_universe} Q;
  flow_array_lower : PArray.array@{flow_array_universe} Q;
  flow_array_upper : PArray.array@{flow_array_universe} Q;
  flow_array_claimed : Q
}.

Definition flow_array_x (w : flow_array_witness) (i : nat) : Q :=
  PArray.get (flow_array_primal w) (flow_array_get (flow_array_columns w) i).
Definition flow_array_p (w : flow_array_witness) (v : nat) : Q :=
  flow_array_get (flow_array_potential w) v.
Definition flow_array_l (w : flow_array_witness) (i : nat) : Q :=
  flow_array_get (flow_array_lower w) i.
Definition flow_array_u (w : flow_array_witness) (i : nat) : Q :=
  flow_array_get (flow_array_upper w) i.

Definition flow_array_add (a : PArray.array@{flow_array_universe} Q) (v : nat) (amount : Q) : PArray.array@{flow_array_universe} Q :=
  PArray.set a (flow_array_index v) (flow_array_get a v + amount).
Definition flow_array_edge_balance (a : PArray.array@{flow_array_universe} Q) (e : flow_edge) (x : Q) :=
  flow_array_add (flow_array_add a (flow_source e) x) (flow_target e) (-x).

Lemma flow_array_add_length a v amount :
  flow_array_length (flow_array_add a v amount) = flow_array_length a.
Proof. unfold flow_array_length, flow_array_add; rewrite PArray.length_set; reflexivity. Qed.
Lemma flow_array_add_get a v amount k :
  (v < flow_array_length a)%nat -> (k < flow_array_length a)%nat ->
  flow_array_get (flow_array_add a v amount) k ==
    flow_array_get a k + (if Nat.eqb k v then amount else 0).
Proof.
  intros Hv Hk; unfold flow_array_get, flow_array_add.
  destruct (Nat.eq_dec k v) as [->|Hne].
  - rewrite Nat.eqb_refl, PArray.get_set_same; [reflexivity|].
    apply flow_array_in_bounds; exact Hv.
  - assert (Nat.eqb k v = false) as Hfalse by (apply Nat.eqb_neq; exact Hne).
    rewrite Hfalse, PArray.get_set_other; [ring|].
    intro Heq; apply Hne; symmetry.
    apply flow_array_index_injective in Heq; [exact Heq| |].
    all: pose proof (Uint63.to_Z_bounded (PArray.length a));
      unfold flow_array_length in *; apply Nat2Z.inj_lt in Hv; apply Nat2Z.inj_lt in Hk;
      rewrite Z2Nat.id in * by lia; lia.
Qed.

Lemma flow_array_edge_balance_get a e x v :
  (flow_source e < flow_array_length a)%nat ->
  (flow_target e < flow_array_length a)%nat ->
  (v < flow_array_length a)%nat ->
  flow_array_get (flow_array_edge_balance a e x) v ==
    flow_array_get a v + flow_incidence e v * x.
Proof.
  intros Hs Ht Hv; unfold flow_array_edge_balance.
  rewrite flow_array_add_get by (rewrite ?flow_array_add_length; assumption).
  rewrite flow_array_add_get by assumption.
  unfold flow_incidence; destruct (Nat.eqb v (flow_source e));
    destruct (Nat.eqb v (flow_target e)); ring.
Qed.

(* Each edge is read once; all witness lookups and balance/column updates
   use primitive arrays.  Indices are validated before any acceptance. *)
Record flow_array_scan_result := FlowArrayScanResult {
  flow_array_scan_ok : bool;
  flow_array_balances : PArray.array@{flow_array_universe} Q;
  flow_array_seen : PArray.array@{flow_array_universe} bool;
  flow_array_primal_sum : Q;
  flow_array_dual_sum : Q;
  flow_array_edge_visits : nat
}.

Definition flow_array_edge_ok (vertices : nat) (w : flow_array_witness)
    (i : nat) (e : flow_edge) (seen : PArray.array@{flow_array_universe} bool) : bool :=
  Nat.ltb (flow_source e) vertices && Nat.ltb (flow_target e) vertices &&
  Z.leb 0 (flow_capacity e) && Z.leb 0 (flow_cost e) &&
  Uint63.ltb (flow_array_get (flow_array_columns w) i) (PArray.length (flow_array_primal w)) &&
  negb (PArray.get seen (flow_array_get (flow_array_columns w) i)) &&
  Qle_bool 0 (flow_array_x w i) &&
  Qle_bool (flow_array_x w i) (inject_Z (flow_capacity e)) &&
  Qle_bool 0 (flow_array_l w i) && Qle_bool 0 (flow_array_u w i) &&
  Qeq_bool (flow_array_p w (flow_source e) - flow_array_p w (flow_target e) -
    flow_array_l w i + flow_array_u w i) (inject_Z (flow_cost e)).

Definition flow_array_step (vertices : nat) (w : flow_array_witness)
    (index : nat) (e : flow_edge) (state : flow_array_scan_result) : flow_array_scan_result :=
  FlowArrayScanResult
    (flow_array_scan_ok state && flow_array_edge_ok vertices w index e (flow_array_seen state))
    (flow_array_edge_balance (flow_array_balances state) e (flow_array_x w index))
    (PArray.set (flow_array_seen state) (flow_array_get (flow_array_columns w) index) true)
    (flow_array_primal_sum state + inject_Z (flow_cost e) * flow_array_x w index)
    (flow_array_dual_sum state + inject_Z (flow_capacity e) * flow_array_u w index)
    (S (flow_array_edge_visits state)).

Fixpoint flow_array_scan (vertices : nat) (w : flow_array_witness)
    (edges : list flow_edge) (index : nat) (state : flow_array_scan_result)
    : flow_array_scan_result :=
  match edges with
  | [] => state
  | e :: rest => flow_array_scan vertices w rest (S index)
      (flow_array_step vertices w index e state)
  end.

Lemma flow_array_scan_visits vertices w edges index state :
  flow_array_edge_visits (flow_array_scan vertices w edges index state) =
    (flow_array_edge_visits state + List.length edges)%nat.
Proof.
  revert index state; induction edges as [|e rest IH]; intros index state; simpl.
  - lia.
  - rewrite IH; cbn [flow_array_step flow_array_edge_visits]; lia.
Qed.

Fixpoint flow_array_edge_sum (edges : list flow_edge) (index : nat)
    (f : nat -> flow_edge -> Q) : Q :=
  match edges with
  | [] => 0
  | e :: rest => f index e + flow_array_edge_sum rest (S index) f
  end.

Lemma flow_array_scan_sums vertices w edges index state :
  flow_array_primal_sum (flow_array_scan vertices w edges index state) ==
    flow_array_primal_sum state + flow_array_edge_sum edges index
      (fun i e => inject_Z (flow_cost e) * flow_array_x w i) /\
  flow_array_dual_sum (flow_array_scan vertices w edges index state) ==
    flow_array_dual_sum state + flow_array_edge_sum edges index
      (fun i e => inject_Z (flow_capacity e) * flow_array_u w i).
Proof.
  revert index state; induction edges as [|e rest IH]; intros index state; simpl.
  - split; ring.
  - destruct (IH (S index) (flow_array_step vertices w index e state)) as [Hp Hd].
    simpl in Hp, Hd; rewrite Hp, Hd; split; ring.
Qed.

Lemma flow_array_scan_valid vertices w edges index state :
  flow_array_scan_ok (flow_array_scan vertices w edges index state) = true ->
  flow_array_scan_ok state = true /\
  forall j, (j < List.length edges)%nat ->
    exists seen, flow_array_edge_ok vertices w (index + j)%nat
      (nth j edges (FlowEdge 0 0 0 0)) seen = true.
Proof.
  revert index state; induction edges as [|e rest IH]; intros index state Hscan; simpl in *.
  - split; [exact Hscan|intros; lia].
  - destruct (IH _ _ Hscan) as [Hfirst Hrest].
    cbn [flow_array_step flow_array_scan_ok] in Hfirst; apply andb_true_iff in Hfirst as [Hstate Hlocal].
    split; [exact Hstate|].
    intros [|j] Hj; simpl.
    + replace (index + 0)%nat with index by lia; eauto.
    + replace (index + S j)%nat with (S index + j)%nat by lia; apply Hrest; lia.
Qed.

Lemma flow_array_scan_balances vertices w edges index state v :
  flow_array_length (flow_array_balances state) = vertices ->
  (v < vertices)%nat ->
  flow_array_scan_ok (flow_array_scan vertices w edges index state) = true ->
  flow_array_get (flow_array_balances (flow_array_scan vertices w edges index state)) v ==
    flow_array_get (flow_array_balances state) v +
    flow_array_edge_sum edges index (fun i e => flow_incidence e v * flow_array_x w i).
Proof.
  revert index state; induction edges as [|e rest IH]; intros index state Hlen Hv Hscan.
  - simpl; ring.
  - simpl in Hscan |- *.
    rewrite IH with (index := S index).
    + cbn [flow_array_step flow_array_balances].
      pose proof (flow_array_scan_valid vertices w (e :: rest) index state Hscan) as [_ Hvalid].
      destruct (Hvalid 0%nat ltac:(simpl; lia)) as [seen Hlocal].
      replace (index + 0)%nat with index in Hlocal by lia; simpl in Hlocal.
      unfold flow_array_edge_ok in Hlocal; repeat rewrite andb_true_iff in Hlocal.
      destruct Hlocal as [[[[[[[[[[Hs Ht] _] _] _] _] _] _] _] _] _].
      apply Nat.ltb_lt in Hs; apply Nat.ltb_lt in Ht.
      rewrite flow_array_edge_balance_get by (rewrite Hlen; assumption).
      simpl; ring.
    + cbn [flow_array_step flow_array_balances]; unfold flow_array_edge_balance.
      rewrite !flow_array_add_length; exact Hlen.
    + exact Hv.
    + exact Hscan.
Qed.

(* Public scan initialization and final validation.  A decoder checks the
   native array allocation limit; check_flow_array also verifies that the
   allocated lengths equal the mathematical dimensions. *)
Definition flow_array_initial (vertices edges : nat) : flow_array_scan_result :=
  FlowArrayScanResult true
    (PArray.make (flow_array_index vertices) 0)
    (PArray.make (flow_array_index edges) false) 0 0 0%nat.

Definition flow_array_shape_ok (g : flow_graph) (w : flow_array_witness)
    (initial : flow_array_scan_result) : bool :=
  Nat.eqb (flow_array_length (flow_array_columns w)) (flow_size g) &&
  Nat.eqb (flow_array_length (flow_array_primal w)) (flow_size g) &&
  Nat.eqb (flow_array_length (flow_array_lower w)) (flow_size g) &&
  Nat.eqb (flow_array_length (flow_array_upper w)) (flow_size g) &&
  Nat.eqb (flow_array_length (flow_array_potential w)) (flow_vertices g) &&
  Nat.eqb (flow_array_length (flow_array_balances initial)) (flow_vertices g) &&
  Nat.eqb (flow_array_length (flow_array_seen initial)) (flow_size g).

(* Reuse the same allocated buffers for admission and the sparse scan. *)
Definition check_flow_array_from_initial (g : flow_graph) (w : flow_array_witness)
    (initial : flow_array_scan_result) : bool :=
  let result := flow_array_scan (flow_vertices g) w (flow_edges g) 0 initial in
  Nat.ltb (flow_entry g) (flow_vertices g) &&
  Nat.ltb (flow_exit g) (flow_vertices g) &&
  negb (Nat.eqb (flow_entry g) (flow_exit g)) &&
  flow_array_shape_ok g w initial && flow_array_scan_ok result &&
  forallb (fun v => Qeq_bool (flow_array_get (flow_array_balances result) v) (flow_supply g v))
    (seq 0 (flow_vertices g)) &&
  Qeq_bool (flow_array_primal_sum result)
    (flow_array_p w (flow_entry g) - flow_array_p w (flow_exit g) + flow_array_dual_sum result) &&
  Qeq_bool (flow_array_claimed w) (flow_array_primal_sum result).

Definition check_flow_array (g : flow_graph) (w : flow_array_witness) : bool :=
  check_flow_array_from_initial g w (flow_array_initial (flow_vertices g) (flow_size g)).

Lemma flow_sum_head n f : flow_sum (S n) f == f 0%nat + flow_sum n (fun i => f (S i)).
Proof.
  induction n; cbn [flow_sum]; [ring|].
  rewrite IHn; ring.
Qed.
Lemma flow_array_edge_sum_indexed edges index f :
  flow_array_edge_sum edges index f ==
  flow_sum (List.length edges) (fun j => f (index + j)%nat (nth j edges (FlowEdge 0 0 0 0))).
Proof.
  revert index; induction edges as [|e rest IH]; intro index; cbn [flow_array_edge_sum List.length].
  - reflexivity.
  - rewrite flow_sum_head; cbn [nth].
    replace (index + 0)%nat with index by lia.
    rewrite IH.
    apply Qplus_comp; [reflexivity|].
    apply flow_sum_ext; intros i Hi.
    replace (S index + i)%nat with (index + S i)%nat by lia; reflexivity.
Qed.

Lemma checked_flow_array_components g w : check_flow_array g w = true ->
  let initial := flow_array_initial (flow_vertices g) (flow_size g) in
  let result := flow_array_scan (flow_vertices g) w (flow_edges g) 0 initial in
  (flow_entry g < flow_vertices g)%nat /\
  (flow_exit g < flow_vertices g)%nat /\
  flow_entry g <> flow_exit g /\
  flow_array_shape_ok g w initial = true /\
  flow_array_scan_ok result = true /\
  (forall v, (v < flow_vertices g)%nat ->
     flow_array_get (flow_array_balances result) v == flow_supply g v) /\
  flow_array_primal_sum result ==
    flow_array_p w (flow_entry g) - flow_array_p w (flow_exit g) + flow_array_dual_sum result /\
  flow_array_claimed w == flow_array_primal_sum result.
Proof.
  unfold check_flow_array, check_flow_array_from_initial; cbn zeta.
  repeat rewrite andb_true_iff.
  intros [[[[[[[Ha Hb] Hneq] Hshape] Hscan] Hbalance] Hobj] Hclaim].
  apply Nat.ltb_lt in Ha; apply Nat.ltb_lt in Hb.
  apply negb_true_iff in Hneq; apply Nat.eqb_neq in Hneq.
  apply Qeq_bool_iff in Hobj; apply Qeq_bool_iff in Hclaim.
  repeat split; try assumption.
  intros v Hv; apply forallb_forall with (x := v) in Hbalance; [|apply in_seq; lia].
  now apply Qeq_bool_iff in Hbalance.
Qed.

Lemma checked_flow_array_local g w i : check_flow_array g w = true ->
  (i < flow_size g)%nat ->
  let e := flow_edge_at g i in
  (flow_source e < flow_vertices g)%nat /\
  (flow_target e < flow_vertices g)%nat /\
  (0 <= flow_capacity e)%Z /\ (0 <= flow_cost e)%Z /\
  0 <= flow_array_x w i /\ flow_array_x w i <= inject_Z (flow_capacity e) /\
  0 <= flow_array_l w i /\ 0 <= flow_array_u w i /\
  flow_array_p w (flow_source e) - flow_array_p w (flow_target e) -
    flow_array_l w i + flow_array_u w i == inject_Z (flow_cost e).
Proof.
  intros Hcheck Hi.
  destruct (checked_flow_array_components _ _ Hcheck) as [_ [_ [_ [_ [Hscan _]]]]].
  destruct (flow_array_scan_valid _ _ _ _ _ Hscan) as [_ Hall].
  destruct (Hall i Hi) as [seen Hlocal].
  change (flow_array_edge_ok (flow_vertices g) w i (flow_edge_at g i) seen = true) in Hlocal.
  unfold flow_array_edge_ok in Hlocal; repeat rewrite andb_true_iff in Hlocal.
  destruct Hlocal as [[[[[[[[[[Hs Ht] Hcap] Hcost] Hcol] Hseen] Hlo] Hhi] Hl] Hu] Heq].
  apply Nat.ltb_lt in Hs; apply Nat.ltb_lt in Ht.
  apply Z.leb_le in Hcap; apply Z.leb_le in Hcost.
  apply Qle_bool_iff in Hlo; apply Qle_bool_iff in Hhi.
  apply Qle_bool_iff in Hl; apply Qle_bool_iff in Hu; apply Qeq_bool_iff in Heq.
  cbn zeta; repeat split; assumption.
Qed.

Lemma checked_flow_array_graph g w : check_flow_array g w = true -> flow_graph_ok g = true.
Proof.
  intro Hcheck.
  destruct (checked_flow_array_components _ _ Hcheck) as [Ha [Hb [Hneq _]]].
  unfold flow_graph_ok; repeat rewrite andb_true_iff.
  repeat split.
  - apply Nat.ltb_lt; exact Ha.
  - apply Nat.ltb_lt; exact Hb.
  - apply negb_true_iff; apply Nat.eqb_neq; exact Hneq.
  - apply forallb_forall; intros e He.
    apply In_nth with (d := FlowEdge 0 0 0 0) in He.
    destruct He as [i [Hi Heq]].
    destruct (checked_flow_array_local _ _ _ Hcheck Hi) as [Hs [Ht [Hcap [Hcost _]]]].
    unfold flow_edge_at in *; rewrite Heq in Hs, Ht, Hcap, Hcost.
    repeat rewrite andb_true_iff; repeat split.
    + apply Nat.ltb_lt; exact Hs.
    + apply Nat.ltb_lt; exact Ht.
    + apply Z.leb_le; exact Hcap.
    + apply Z.leb_le; exact Hcost.
Qed.

Lemma checked_flow_array_primal g w : check_flow_array g w = true ->
  flow_feasible g (flow_array_x w).
Proof.
  intro Hcheck; split.
  - intros i Hi; destruct (checked_flow_array_local _ _ _ Hcheck Hi)
      as [_ [_ [_ [_ [Hlo [Hhi _]]]]]]; auto.
  - intros v Hv.
    destruct (checked_flow_array_components _ _ Hcheck)
      as [_ [_ [_ [Hshape [Hscan [Hbalance _]]]]]].
    assert (Hlen : flow_array_length
      (flow_array_balances (flow_array_initial (flow_vertices g) (flow_size g))) = flow_vertices g).
    { unfold flow_array_shape_ok in Hshape; repeat rewrite andb_true_iff in Hshape.
      destruct Hshape as [[[[[[H1 H2] H3] H4] H5] H6] H7].
      now apply Nat.eqb_eq in H6. }
    pose proof (flow_array_scan_balances _ _ _ _ _ _ Hlen Hv Hscan) as Hscanbalance.
    rewrite flow_array_edge_sum_indexed in Hscanbalance.
    cbn [flow_array_initial flow_array_balances flow_array_get] in Hscanbalance.
    rewrite flow_array_make_get in Hscanbalance.
    match type of Hscanbalance with ?lhs == _ =>
      change (lhs == 0 + flow_balance g (flow_array_x w) v) in Hscanbalance end.
    specialize (Hbalance v Hv); lra.
Qed.

Theorem checked_flow_array_sound g w : check_flow_array g w = true ->
  flow_feasible g (flow_array_x w) /\
  flow_array_claimed w == flow_objective g (flow_array_x w) /\
  forall x, flow_feasible g x -> flow_objective g x <= flow_array_claimed w.
Proof.
  intro Hcheck.
  destruct (checked_flow_array_components _ _ Hcheck)
    as [_ [_ [_ [_ [Hscan [Hbalance [Hobj Hclaim]]]]]]].
  pose proof (flow_array_scan_sums (flow_vertices g) w (flow_edges g) 0
    (flow_array_initial (flow_vertices g) (flow_size g))) as [Hp Hd].
  rewrite flow_array_edge_sum_indexed in Hp, Hd.
  cbn [flow_array_initial flow_array_primal_sum flow_array_dual_sum] in Hp, Hd.
  assert (Hprimal : flow_array_claimed w == flow_objective g (flow_array_x w)).
  { rewrite Hclaim, Hp; unfold flow_objective, flow_edge_at, flow_size; cbn; ring. }
  split; [apply checked_flow_array_primal; exact Hcheck|].
  split; [exact Hprimal|].
  intros x Hx.
  rewrite Hclaim, Hobj, Hd.
  setoid_replace (flow_array_p w (flow_entry g) - flow_array_p w (flow_exit g) +
    (0 + flow_sum (List.length (flow_edges g))
      (fun j => inject_Z (flow_capacity (nth j (flow_edges g) (FlowEdge 0 0 0 0))) * flow_array_u w j)))
    with (flow_array_p w (flow_entry g) - flow_array_p w (flow_exit g) +
      flow_sum (flow_size g) (fun i => inject_Z (flow_capacity (flow_edge_at g i)) * flow_array_u w i))
    by (unfold flow_size, flow_edge_at; ring).
  apply flow_dual_function_bound with (lower := flow_array_l w).
  - apply checked_flow_array_graph with (w := w); exact Hcheck.
  - exact Hx.
  - intros i Hi; destruct (checked_flow_array_local _ _ _ Hcheck Hi)
      as [_ [_ [_ [_ [_ [_ [Hl [Hu Heq]]]]]]]]; auto.
Qed.

Theorem checked_flow_array_bounds_completed_path g w counts charge :
  check_flow_array g w = true -> flow_prefix g (flow_exit g) counts charge ->
  (forall i, (i < flow_size g)%nat -> counts i <= inject_Z (flow_capacity (flow_edge_at g i))) ->
  charge <= flow_array_claimed w.
Proof.
  intros Hcheck Hp Hcaps.
  destruct (flow_completed_path_feasible _ _ _ Hp Hcaps) as [Hfeasible Hcharge].
  destruct (checked_flow_array_sound _ _ Hcheck) as [_ [_ Hbound]].
  rewrite Hcharge; apply Hbound; exact Hfeasible.
Qed.

(* Decoded list packets are converted once.  Mathematical column numbers are
   validated before conversion to uint63, so malformed large indices cannot
   wrap around to a different valid column.  Duplicate columns are checked
   by the sparse scan's seen array, not by a quadratic list scan. *)
Definition flow_indexed_input_shape (g:flow_graph) (w:flow_witness) : bool :=
 fst(flow_input_shape_work g w).
Lemma flow_indexed_input_shape_reference g w : flow_indexed_input_shape g w=
  let edge_count := flow_size g in
  Nat.eqb (List.length (flow_columns w)) edge_count &&
  Nat.eqb (List.length (flow_primal w)) edge_count &&
  Nat.eqb (List.length (flow_potential w)) (flow_vertices g) &&
  Nat.eqb (List.length (flow_lower w)) edge_count &&
  Nat.eqb (List.length (flow_upper w)) edge_count &&
  forallb (fun column => Nat.ltb column edge_count && count_array_dimension_ok column)
    (flow_columns w).

Proof. apply flow_input_shape_reference. Qed.

Record flow_conversion_work := FlowConversionWork {
 flow_shape_nodes : nat;
 flow_column_map_nodes : nat;
 flow_array_construction : array_construction_work
}.
Definition flow_array_witness_of_list_work (g:flow_graph) (w:flow_witness)
 : option flow_array_witness * flow_conversion_work :=
 let '(shape,shape_work):=flow_input_shape_work g w in
 if shape then
 let '(column_list,map_work):=construction_map flow_array_index(flow_columns w) in
 let '(columns,wc):=count_array_of_list_work (flow_array_index 0) column_list in
 let '(primal,wx):=count_array_of_list_work 0 (flow_primal w) in
 let '(potential,wp):=count_array_of_list_work 0 (flow_potential w) in
 let '(lower,wl):=count_array_of_list_work 0 (flow_lower w) in
 let '(upper,wu):=count_array_of_list_work 0 (flow_upper w) in
 (match columns,primal,potential,lower,upper with
 |Some c,Some x,Some p,Some l,Some u=>Some(FlowArrayWitness c x p l u(flow_claimed w))
 |_,_,_,_,_=>None end,
 FlowConversionWork shape_work map_work
 (construction_add wc(construction_add wx(construction_add wp(construction_add wl wu)))))
 else (None,FlowConversionWork shape_work 0 construction_zero).
Definition flow_array_witness_of_list g w := fst(flow_array_witness_of_list_work g w).
Lemma flow_array_witness_of_list_reference g w : flow_array_witness_of_list g w=
  if flow_indexed_input_shape g w then
    match count_array_of_list (flow_array_index 0) (map flow_array_index (flow_columns w)),
          count_array_of_list 0 (flow_primal w),
          count_array_of_list 0 (flow_potential w),
          count_array_of_list 0 (flow_lower w),
          count_array_of_list 0 (flow_upper w) with
    | Some columns, Some primal, Some potential, Some lower, Some upper =>
        Some (FlowArrayWitness columns primal potential lower upper (flow_claimed w))
    | _, _, _, _, _ => None
    end
  else None.

Proof.
 unfold flow_array_witness_of_list,flow_array_witness_of_list_work,flow_indexed_input_shape.
 destruct(flow_input_shape_work g w)as[shape shape_work];cbn [fst];destruct shape;[|reflexivity].
 rewrite construction_map_exact.
 destruct(count_array_of_list_work (flow_array_index 0)(map flow_array_index(flow_columns w)))as[c wc]eqn:Ec.
 destruct(count_array_of_list_work 0(flow_primal w))as[x wx]eqn:Ex.
 destruct(count_array_of_list_work 0(flow_potential w))as[p wp]eqn:Ep.
 destruct(count_array_of_list_work 0(flow_lower w))as[l wl]eqn:El.
 destruct(count_array_of_list_work 0(flow_upper w))as[u wu]eqn:Eu.
 rewrite <- !count_array_of_list_work_refines.
 rewrite Ec,Ex,Ep,El,Eu;reflexivity.
Qed.

Definition check_flow_indexed (g : flow_graph) (w : flow_witness) : bool :=
  match flow_array_witness_of_list g w with
  | Some a => check_flow_array g a
  | None => false
  end.

Lemma flow_indexed_shape_components g w : flow_indexed_input_shape g w = true ->
  List.length (flow_columns w) = flow_size g /\
  List.length (flow_primal w) = flow_size g /\
  List.length (flow_potential w) = flow_vertices g /\
  List.length (flow_lower w) = flow_size g /\
  List.length (flow_upper w) = flow_size g /\
  forall i, (i < flow_size g)%nat ->
    (nth i (flow_columns w) 0%nat < flow_size g)%nat /\
    (Z.of_nat (nth i (flow_columns w) 0%nat) < Uint63.wB)%Z.
Proof.
  rewrite flow_indexed_input_shape_reference; repeat rewrite andb_true_iff.
  intros [[[[[Hcols Hprimal] Hpotential] Hlower] Hupper] Hindices].
  apply Nat.eqb_eq in Hcols; apply Nat.eqb_eq in Hprimal.
  apply Nat.eqb_eq in Hpotential; apply Nat.eqb_eq in Hlower; apply Nat.eqb_eq in Hupper.
  split; [exact Hcols|]; split; [exact Hprimal|]; split; [exact Hpotential|].
  split; [exact Hlower|]; split; [exact Hupper|].
  intros i Hi.
  apply forallb_forall with (x := nth i (flow_columns w) 0%nat) in Hindices;
    [apply andb_true_iff in Hindices as [Hrange Hnative]|apply nth_In; lia].
  split.
  - now apply Nat.ltb_lt in Hrange.
  - unfold count_array_dimension_ok in Hnative; now apply Z.ltb_lt in Hnative.
Qed.

Lemma flow_array_witness_of_list_values g w a :
  flow_array_witness_of_list g w = Some a ->
  flow_array_claimed a = flow_claimed w /\
  (forall i, (i < flow_size g)%nat -> flow_array_x a i = flow_x w i) /\
  (forall i, (i < flow_size g)%nat -> flow_array_l a i = flow_l w i) /\
  (forall i, (i < flow_size g)%nat -> flow_array_u a i = flow_u w i) /\
  (forall v, (v < flow_vertices g)%nat -> flow_array_p a v = flow_p w v).
Proof.
  rewrite flow_array_witness_of_list_reference.
  destruct (flow_indexed_input_shape g w) eqn:Hshape; [|discriminate].
  destruct (count_array_of_list (flow_array_index 0) (map flow_array_index (flow_columns w)))
    as [columns|] eqn:Hcolumns; [|discriminate].
  destruct (count_array_of_list 0 (flow_primal w)) as [primal|] eqn:Hprimal; [|discriminate].
  destruct (count_array_of_list 0 (flow_potential w)) as [potential|] eqn:Hpotential; [|discriminate].
  destruct (count_array_of_list 0 (flow_lower w)) as [lower|] eqn:Hlower; [|discriminate].
  destruct (count_array_of_list 0 (flow_upper w)) as [upper|] eqn:Hupper; [|discriminate].
  intros Heq; inversion Heq; subst a; clear Heq.
  destruct (flow_indexed_shape_components _ _ Hshape)
    as [Hnc [Hnx [Hnp [Hnl [Hnu Hrange]]]]].
  repeat split.
  - intros i Hi.
    unfold flow_array_x, flow_x; cbn [flow_array_columns flow_array_primal].
    change (PArray.get primal (count_array_get columns i) =
      nth (nth i (flow_columns w) 0%nat) (flow_primal w) 0).
    rewrite (count_array_of_list_get _ _ _ _ Hcolumns i) by (rewrite length_map, Hnc; exact Hi).
    rewrite map_nth.
    change (count_array_get primal (nth i (flow_columns w) 0%nat) =
      nth (nth i (flow_columns w) 0%nat) (flow_primal w) 0).
    apply count_array_of_list_get with (default := 0); [exact Hprimal|].
    rewrite Hnx; exact (proj1 (Hrange i Hi)).
  - intros i Hi.
    unfold flow_array_l, flow_l; cbn [flow_array_lower].
    apply count_array_of_list_get with (default := 0); [exact Hlower|rewrite Hnl; exact Hi].
  - intros i Hi.
    unfold flow_array_u, flow_u; cbn [flow_array_upper].
    apply count_array_of_list_get with (default := 0); [exact Hupper|rewrite Hnu; exact Hi].
  - intros v Hv.
    unfold flow_array_p, flow_p; cbn [flow_array_potential].
    apply count_array_of_list_get with (default := 0); [exact Hpotential|rewrite Hnp; exact Hv].
Qed.

Theorem check_flow_indexed_array_acceptance g w : check_flow_indexed g w = true ->
  exists a, flow_array_witness_of_list g w = Some a /\ check_flow_array g a = true /\
    flow_array_claimed a = flow_claimed w.
Proof.
  unfold check_flow_indexed.
  destruct (flow_array_witness_of_list g w) as [a|] eqn:Hconvert; [|discriminate].
  intro Hcheck; exists a; split; [reflexivity|]; split; [exact Hcheck|].
  exact (proj1 (flow_array_witness_of_list_values _ _ _ Hconvert)).
Qed.

Theorem checked_flow_indexed_sound g w : check_flow_indexed g w = true ->
  flow_feasible g (flow_x w) /\ flow_claimed w == flow_objective g (flow_x w) /\
  forall x, flow_feasible g x -> flow_objective g x <= flow_claimed w.
Proof.
  intro Hcheck.
  destruct (check_flow_indexed_array_acceptance _ _ Hcheck) as [a [Hconvert [Ha Hclaim]]].
  destruct (checked_flow_array_sound _ _ Ha) as [Hfeasible [Hobjective Hbound]].
  destruct (flow_array_witness_of_list_values _ _ _ Hconvert) as [_ [Hx _]].
  assert (Hobj : flow_objective g (flow_array_x a) == flow_objective g (flow_x w)).
  { unfold flow_objective; apply flow_sum_ext; intros i Hi; rewrite Hx by exact Hi; reflexivity. }
  split.
  - destruct Hfeasible as [Hbounds Hbalance]; split.
    + intros i Hi; rewrite <- Hx by exact Hi; apply Hbounds; exact Hi.
    + intros v Hv; rewrite <- (Hbalance v Hv); unfold flow_balance.
      apply flow_sum_ext; intros i Hi; rewrite Hx by exact Hi; reflexivity.
  - split.
    + rewrite <- Hclaim; transitivity (flow_objective g (flow_array_x a)); assumption.
    + rewrite <- Hclaim; exact Hbound.
Qed.

Theorem checked_flow_indexed_bounds_completed_path g w counts charge :
  check_flow_indexed g w = true -> flow_prefix g (flow_exit g) counts charge ->
  (forall i, (i < flow_size g)%nat -> counts i <= inject_Z (flow_capacity (flow_edge_at g i))) ->
  charge <= flow_claimed w.
Proof.
  intros Hcheck Hp Hcaps.
  destruct (flow_completed_path_feasible _ _ _ Hp Hcaps) as [Hfeasible Hcharge].
  destruct (checked_flow_indexed_sound _ _ Hcheck) as [_ [_ Hbound]].
  rewrite Hcharge; apply Hbound; exact Hfeasible.
Qed.

(* Instrumented execution shares the actual sparse scans.  Counts are local
   edge/vertex visits, not a claim that rational arithmetic or the integer
   conversions used for indices have unit bit cost. *)
Definition check_flow_array_detailed_work (g : flow_graph) (w : flow_array_witness)
    : bool * (nat * nat) :=
  let initial := flow_array_initial (flow_vertices g) (flow_size g) in
  let result := flow_array_scan (flow_vertices g) w (flow_edges g) 0 initial in
  let vertices := count_scan_with_work
    (fun v => (Qeq_bool (flow_array_get (flow_array_balances result) v) (flow_supply g v), 1%nat))
    (seq 0 (flow_vertices g)) in
  (Nat.ltb (flow_entry g) (flow_vertices g) &&
   Nat.ltb (flow_exit g) (flow_vertices g) &&
   negb (Nat.eqb (flow_entry g) (flow_exit g)) &&
   flow_array_shape_ok g w initial && flow_array_scan_ok result && fst vertices &&
   Qeq_bool (flow_array_primal_sum result)
     (flow_array_p w (flow_entry g) - flow_array_p w (flow_exit g) + flow_array_dual_sum result) &&
   Qeq_bool (flow_array_claimed w) (flow_array_primal_sum result),
   (flow_array_edge_visits result, snd vertices)).

Theorem check_flow_array_detailed_work_refines g w :
  fst (check_flow_array_detailed_work g w) = check_flow_array g w.
Proof.
  unfold check_flow_array_detailed_work, check_flow_array, check_flow_array_from_initial; cbn zeta; cbn [fst].
  rewrite count_scan_with_work_boolean; reflexivity.
Qed.

Theorem check_flow_array_detailed_work_visits g w :
  snd (check_flow_array_detailed_work g w) = (flow_size g, flow_vertices g).
Proof.
  unfold check_flow_array_detailed_work; cbn zeta; cbn [snd].
  rewrite flow_array_scan_visits; cbn [flow_array_initial flow_array_edge_visits].
  rewrite (count_scan_with_work_uniform _ _ _ 1%nat) by reflexivity.
  rewrite length_seq; unfold flow_size; f_equal; lia.
Qed.

Definition check_flow_indexed_with_work (g : flow_graph) (w : flow_witness) : bool * nat :=
  match flow_array_witness_of_list g w with
  | Some a => let result := check_flow_array_detailed_work g a in
      (fst result, fst (snd result))
  | None => (false, 0%nat)
  end.

Theorem check_flow_indexed_with_work_refines g w :
  fst (check_flow_indexed_with_work g w) = check_flow_indexed g w.
Proof.
  unfold check_flow_indexed_with_work, check_flow_indexed.
  destruct (flow_array_witness_of_list g w); [|reflexivity].
  cbn [fst]; apply check_flow_array_detailed_work_refines.
Qed.

Theorem check_flow_indexed_with_work_exact_visits g w :
  fst (check_flow_indexed_with_work g w) = true ->
  snd (check_flow_indexed_with_work g w) = flow_size g.
Proof.
  unfold check_flow_indexed_with_work.
  destruct (flow_array_witness_of_list g w); [|discriminate].
  intro Haccepted; cbn [snd]; rewrite check_flow_array_detailed_work_visits; reflexivity.
Qed.

Theorem check_flow_indexed_with_work_visit_bound g w :
  (snd (check_flow_indexed_with_work g w) <= flow_size g)%nat.
Proof.
  unfold check_flow_indexed_with_work.
  destruct (flow_array_witness_of_list g w); cbn [snd]; [|lia].
  rewrite check_flow_array_detailed_work_visits; cbn [fst]; lia.
Qed.
