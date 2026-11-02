(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Array refinement of the complete collecting numeric checker. Semantic
   successors are computed once per annotation, in the combined coverage,
   count-edge and charge pass. The LP adapter uses the proved sparse checker
   directly; it does not rerun the list LP checker. Primitive array and uint63
   specifications are the published runtime boundary. Dense count comparisons,
   semantic operations, conversion and arithmetic bit costs remain explicit. *)
From Stdlib Require Import List Bool Arith ZArith QArith Lia Lqa PArray Uint63.
From WcetProof Require Import Invariant InvariantArray Count CountArray CountFlow
  CountFlowArray Flow FlowArray MachineRoundCore MachineProgram CollectingFinite
  CollectingTimedRound CollectingProgram CollectingInvariant CollectingGraph
  CollectingExecution CollectingCertificate CollectingFiniteCertificate
  LocalMachineProgram LocalRoundTiming.
Import ListNotations.
Local Open Scope Q_scope.

Record collecting_index_tables := CollectingIndexTables {
  collecting_table_invariants : immutable_invariant_arrays collecting_annotation;
  collecting_table_edges : PArray.array@{count_array_universe} (option (list nat));
  collecting_table_count_edges : PArray.array@{count_array_universe} (option count_edge);
  collecting_table_flow_edges : PArray.array@{count_array_universe} flow_edge;
  collecting_table_projection : PArray.array@{count_array_universe} nat;
  collecting_table_flow_size : nat
}.

Definition collecting_index_input_shape certificate :=
  collecting_finite_certificate_shape certificate &&
    Nat.eqb (List.length (collecting_finite_projection certificate))
      (List.length (collecting_finite_annotations certificate)).

Definition collecting_index_tables_of_certificate certificate :=
  if collecting_index_input_shape certificate then
    match invariant_array_of_lists (collecting_finite_entry certificate)
        (collecting_finite_annotations certificate) (collecting_finite_coverage certificate),
      count_array_of_list None (map (@Some (list nat)) (collecting_finite_edges certificate)),
      count_array_of_list None (map (@Some count_edge)
        (count_edges (collecting_finite_count_graph certificate))),
      count_array_of_list (FlowEdge 0 0 0 0)
        (flow_edges (collecting_finite_flow_graph certificate)),
      count_array_of_list 0%nat (collecting_finite_projection certificate) with
    | Some invariants, Some references, Some counts, Some flows, Some projection =>
        Some (CollectingIndexTables invariants references counts flows projection
          (flow_size (collecting_finite_flow_graph certificate)))
    | _, _, _, _, _ => None
    end
  else None.

Definition collecting_table_certificate certificate tables :=
  CollectingCertificate (invariant_array_evidence (collecting_table_invariants tables))
    (collecting_finite_count_graph certificate) (collecting_finite_count_witness certificate)
    (collecting_finite_flow_graph certificate) (collecting_finite_flow_witness certificate)
    (collecting_finite_projection certificate)
    (invariant_array_lookup (collecting_table_edges tables)).

Record collecting_tables_represent certificate tables : Prop := {
  collecting_tables_count_edge : forall index,
    invariant_array_lookup (collecting_table_count_edges tables) index =
      nth_error (count_edges (collecting_finite_count_graph certificate)) index;
  collecting_tables_flow_edge : forall index,
    (index < flow_size (collecting_finite_flow_graph certificate))%nat ->
    count_array_get (collecting_table_flow_edges tables) index =
      flow_edge_at (collecting_finite_flow_graph certificate) index;
  collecting_tables_flow_size : collecting_table_flow_size tables =
    flow_size (collecting_finite_flow_graph certificate);
  collecting_tables_projection : forall index,
    (index < annotation_count (collecting_certificate_invariants
      (collecting_table_certificate certificate tables)))%nat ->
    count_array_get (collecting_table_projection tables) index =
      count_flow_project (collecting_finite_projection certificate) index
}.

Theorem collecting_index_tables_correct certificate tables :
  collecting_index_tables_of_certificate certificate = Some tables ->
  collecting_tables_represent certificate tables.
Proof.
  unfold collecting_index_tables_of_certificate,collecting_index_input_shape.
  destruct (collecting_finite_certificate_shape certificate &&
    Nat.eqb (List.length (collecting_finite_projection certificate))
      (List.length (collecting_finite_annotations certificate))) eqn:Hshape; [|discriminate].
  apply andb_true_iff in Hshape as [_ Hlength]; apply Nat.eqb_eq in Hlength.
  destruct (invariant_array_of_lists (collecting_finite_entry certificate)
    (collecting_finite_annotations certificate) (collecting_finite_coverage certificate))
    as [invariants|] eqn:Hi; [|discriminate].
  destruct (count_array_of_list None (map (@Some (list nat)) (collecting_finite_edges certificate)))
    as [references|] eqn:Hr; [|discriminate].
  destruct (count_array_of_list None (map (@Some count_edge)
    (count_edges (collecting_finite_count_graph certificate)))) as [counts|] eqn:Hc; [|discriminate].
  destruct (count_array_of_list (FlowEdge 0 0 0 0)
    (flow_edges (collecting_finite_flow_graph certificate))) as [flows|] eqn:Hf; [|discriminate].
  destruct (count_array_of_list 0%nat (collecting_finite_projection certificate))
    as [projection|] eqn:Hp; [|discriminate].
  intro Heq; inversion Heq; subst tables; clear Heq; constructor; cbn.
  - intro index; now apply invariant_array_of_list_lookup.
  - intros index Hindex; unfold flow_edge_at.
    now apply count_array_of_list_get with (default := FlowEdge 0 0 0 0).
  - reflexivity.
  - intros index Hindex.
    destruct (invariant_array_of_lists_lengths _ _ _ Hi) as [Hannotations _].
    cbn [collecting_table_certificate collecting_certificate_invariants
      invariant_array_evidence annotation_count] in Hindex.
    unfold count_flow_project. apply count_array_of_list_get with (default := 0%nat); [exact Hp|lia].
Qed.

Definition collecting_indexed_output_ok program parameters certificate tables source
    (output : collecting_timed_output) target reference :=
  let evidence := collecting_certificate_invariants (collecting_table_certificate certificate tables) in
  match bounded_annotation evidence target,
    invariant_array_lookup (collecting_table_count_edges tables) reference with
  | Some upper, Some edge =>
      match count_dimension edge with
      | Some dimension =>
          count_valid_edge (collecting_finite_count_graph certificate) edge &&
          Nat.eqb (count_source edge) source && Nat.eqb (count_target edge) target &&
          (if Nat.ltb dimension (collecting_table_flow_size tables) then
             collecting_annotation_leb
               (collecting_annotation_reify program (collecting_timed_after output)) upper &&
             Qle_bool (local_round_charge (local_machine_delay parameters)
               (collecting_timed_output_label output))
               (inject_Z (flow_cost (count_array_get (collecting_table_flow_edges tables) dimension)))
           else false)
      | None => false end
  | _, _ => false end.

Lemma collecting_indexed_output_refines program parameters certificate tables source output target reference :
  collecting_tables_represent certificate tables ->
  collecting_indexed_output_ok program parameters certificate tables source output target reference = true ->
  collecting_graph_output_ok program parameters
    (collecting_certificate_invariants (collecting_table_certificate certificate tables))
    (collecting_finite_count_graph certificate) (collecting_finite_flow_graph certificate)
    source output target reference = true.
Proof.
  intro Htables; unfold collecting_indexed_output_ok, collecting_graph_output_ok; cbn zeta.
  rewrite (collecting_tables_count_edge _ _ Htables), (collecting_tables_flow_size _ _ Htables).
  destruct (bounded_annotation _ target) as [upper|]; [|discriminate].
  destruct (nth_error _ reference) as [edge|]; [|discriminate].
  destruct (count_dimension edge) as [dimension|]; [|discriminate].
  destruct (Nat.ltb dimension (flow_size (collecting_finite_flow_graph certificate))) eqn:Hd.
  - apply Nat.ltb_lt in Hd. rewrite (collecting_tables_flow_edge _ _ Htables _ Hd).
    rewrite !andb_true_iff; tauto.
  - rewrite !andb_false_r; discriminate.
Qed.

Fixpoint collecting_indexed_outputs_work program parameters certificate tables source outputs refs edges
    : bool * nat :=
  match outputs, refs, edges with
  | [], [], [] => (true,0%nat)
  | output::outputs', Some target::refs', edge::edges' =>
      let here := collecting_indexed_output_ok program parameters certificate tables source output target edge in
      let rest := collecting_indexed_outputs_work program parameters certificate tables source outputs' refs' edges' in
      (here && fst rest, S (snd rest))
  | _, _, _ => (false,0%nat) end.

Lemma collecting_indexed_outputs_refine program parameters certificate tables source outputs refs edges :
  collecting_tables_represent certificate tables ->
  fst (collecting_indexed_outputs_work program parameters certificate tables source outputs refs edges) = true ->
  collecting_graph_outputs_ok program parameters
    (collecting_certificate_invariants (collecting_table_certificate certificate tables))
    (collecting_finite_count_graph certificate) (collecting_finite_flow_graph certificate)
    source outputs refs edges = true.
Proof.
  intro Htables; revert refs edges; induction outputs as [|output outputs IH];
    intros refs edges; destruct refs as [|[target|] refs], edges as [|edge edges];
    cbn; try discriminate; auto.
  rewrite !andb_true_iff; intros [Hhere Hrest]; split.
  - eapply collecting_indexed_output_refines; eauto.
  - now apply IH.
Qed.

Lemma collecting_indexed_outputs_visits program parameters certificate tables source outputs refs edges :
  (snd (collecting_indexed_outputs_work program parameters certificate tables source outputs refs edges)
    <= List.length refs)%nat.
Proof.
  revert refs edges; induction outputs; intros refs edges;
    destruct refs as [|[target|] refs], edges; cbn; try lia.
  specialize (IHoutputs refs edges); lia.
Qed.

Lemma collecting_indexed_outputs_exact program parameters certificate tables source outputs refs edges :
  fst (collecting_indexed_outputs_work program parameters certificate tables source outputs refs edges) = true ->
  snd (collecting_indexed_outputs_work program parameters certificate tables source outputs refs edges) = List.length refs.
Proof.
  revert refs edges; induction outputs; intros refs edges;
    destruct refs as [|[target|] refs], edges; cbn; try discriminate; auto.
  rewrite andb_true_iff; intros [_ Hrest]; now rewrite (IHoutputs _ _ Hrest).
Qed.

Definition collecting_indexed_row_work program parameters certificate tables source : bool * nat :=
  let evidence := collecting_certificate_invariants (collecting_table_certificate certificate tables) in
  match bounded_annotation evidence source, coverage_at evidence source,
    invariant_array_lookup (collecting_table_edges tables) source with
  | Some annotation, Some refs, Some edges =>
      match collecting_program_prepare program (local_machine_bridge_parameters parameters)
        (local_machine_delay parameters) (collecting_annotation_meaning annotation) with
      | RoundCoreUnknown _ => (false,0%nat)
      | RoundCoreSuccess outputs =>
          let checked := collecting_indexed_outputs_work program parameters certificate tables source outputs refs edges in
          (collecting_annotation_admitb program parameters annotation &&
            (if collecting_program_terminal program (fst (collecting_annotation_meaning annotation)) then
              Nat.eqb (count_array_get (collecting_table_projection tables) source)
                (flow_exit (collecting_finite_flow_graph certificate)) else true) && fst checked,
            snd checked)
      end
  | _, _, _ => (false,0%nat) end.

Lemma collecting_indexed_row_refines program parameters certificate tables source :
  collecting_tables_represent certificate tables ->
  (source < annotation_count (collecting_certificate_invariants
    (collecting_table_certificate certificate tables)))%nat ->
  fst (collecting_indexed_row_work program parameters certificate tables source) = true ->
  collecting_graph_row_ok program parameters
    (collecting_certificate_invariants (collecting_table_certificate certificate tables))
    (collecting_finite_count_graph certificate) (collecting_finite_flow_graph certificate)
    (collecting_finite_projection certificate) (invariant_array_lookup (collecting_table_edges tables)) source = true.
Proof.
  intros Htables Hsource; unfold collecting_indexed_row_work, collecting_graph_row_ok; cbn zeta.
  destruct (bounded_annotation _ source) as [annotation|]; [|discriminate].
  destruct (coverage_at _ source) as [refs|]; [|discriminate].
  destruct (invariant_array_lookup _ source) as [edges|]; [|discriminate].
  destruct (collecting_program_prepare _ _ _ _) as [outputs|reason]; [|cbn; rewrite andb_false_r; discriminate].
  cbn [fst]; rewrite (collecting_tables_projection _ _ Htables _ Hsource).
  rewrite !andb_true_iff; intros [[Hadmit Hterminal] Houtputs]; repeat split; try assumption.
  eapply collecting_indexed_outputs_refine; eauto.
Qed.

Definition collecting_indexed_rows_work program parameters certificate tables :=
  let count := annotation_count (collecting_certificate_invariants (collecting_table_certificate certificate tables)) in
  let scanned := count_scan_with_work (collecting_indexed_row_work program parameters certificate tables) (seq 0 count) in
  (Nat.eqb count (count_nodes (collecting_finite_count_graph certificate)) && fst scanned,
    (count,snd scanned)).

Lemma collecting_indexed_rows_refine program parameters certificate tables :
  collecting_tables_represent certificate tables ->
  fst (collecting_indexed_rows_work program parameters certificate tables) = true ->
  collecting_certificate_rows_ok program parameters (collecting_table_certificate certificate tables) = true.
Proof.
  intro Htables; unfold collecting_indexed_rows_work; cbn zeta.
  cbn [fst]; rewrite count_scan_with_work_boolean, andb_true_iff.
  intros [Hcount Hrows]. unfold collecting_certificate_rows_ok,collecting_graph_rows_ok; cbn.
  apply andb_true_iff; split; [exact Hcount|].
  apply forallb_forall; intros source Hin. apply forallb_forall with (x:=source) in Hrows; [|exact Hin].
  eapply collecting_indexed_row_refines; [exact Htables|apply in_seq in Hin; exact (proj2 Hin)|exact Hrows].
Qed.

Fixpoint collecting_capacity_zip bounds edges :=
  match bounds,edges with
  | [],[] => true
  | bound::bounds',edge::edges' => Z.eqb bound (flow_capacity edge) && collecting_capacity_zip bounds' edges'
  | _,_ => false end.

Lemma collecting_capacity_zip_checked bounds edges : collecting_capacity_zip bounds edges = true ->
  List.length bounds = List.length edges /\ forall index, (index < List.length edges)%nat ->
    nth index bounds 0%Z = flow_capacity (nth index edges (FlowEdge 0 0 0 0)).
Proof.
  revert edges; induction bounds; intros edges; destruct edges; cbn; try discriminate.
  - intros; split; [reflexivity|lia].
  - rewrite andb_true_iff, Z.eqb_eq; intros [Hhead Htail].
    destruct (IHbounds _ Htail) as [Hlength Hnth]; split; [lia|].
    intros [|index] Hindex; cbn; [exact Hhead|apply Hnth; lia].
Qed.

Definition collecting_indexed_capacities certificate :=
  Nat.eqb (count_dimensions (collecting_finite_count_graph certificate))
    (flow_size (collecting_finite_flow_graph certificate)) &&
  collecting_capacity_zip (count_upper (collecting_finite_count_witness certificate))
    (flow_edges (collecting_finite_flow_graph certificate)).

Lemma collecting_indexed_capacities_checked certificate : collecting_indexed_capacities certificate = true ->
  count_flow_capacities (collecting_finite_count_graph certificate)
    (collecting_finite_count_witness certificate) (collecting_finite_flow_graph certificate).
Proof.
  unfold collecting_indexed_capacities, count_flow_capacities.
  rewrite andb_true_iff, Nat.eqb_eq; intros [Hdim Hzip]; split; [exact Hdim|].
  exact (proj2 (collecting_capacity_zip_checked _ _ Hzip)).
Qed.

Record collecting_indexed_work := CollectingIndexedWork {
  collecting_indexed_annotation_visits : nat;
  collecting_indexed_coverage_visits : nat;
  collecting_indexed_count_visits : nat;
  collecting_indexed_projection_visits : nat;
  collecting_indexed_flow_visits : nat
}.
Definition collecting_indexed_zero_work := CollectingIndexedWork 0 0 0 0 0.

Definition collecting_check_indexed_with_work program parameters registers certificate
    : collecting_check_result * collecting_indexed_work :=
  if machine_program_admitted program && local_machine_parameters_admitted parameters &&
    collecting_finite_registers_admitb registers then
    if collecting_index_input_shape certificate then
      match collecting_index_tables_of_certificate certificate with
      | None => (CollectingUnknown,collecting_indexed_zero_work)
      | Some tables =>
          let rows := collecting_indexed_rows_work program parameters certificate tables in
          let counts := check_count_indexed_with_work (collecting_finite_count_graph certificate)
            (collecting_finite_count_witness certificate) in
          let projection := check_count_flow_indexed_with_work (collecting_finite_count_graph certificate)
            (collecting_finite_flow_graph certificate) (collecting_finite_projection certificate) in
          let flow := check_flow_indexed_with_work (collecting_finite_flow_graph certificate)
            (collecting_finite_flow_witness certificate) in
          let accepted := collecting_certificate_initial_ok program registers (collecting_table_certificate certificate tables) &&
            fst rows && fst counts && fst projection && collecting_indexed_capacities certificate && fst flow in
          (if accepted then CollectingAccepted (flow_claimed (collecting_finite_flow_witness certificate))
           else CollectingInvalidEvidence,
           CollectingIndexedWork (fst (snd rows)) (snd (snd rows)) (snd counts) (snd projection) (snd flow))
      end
    else (CollectingInvalidEvidence,collecting_indexed_zero_work)
  else (CollectingUnknown,collecting_indexed_zero_work).

Definition collecting_check_indexed program parameters registers certificate :=
  fst (collecting_check_indexed_with_work program parameters registers certificate).

Theorem collecting_indexed_accepted_components program parameters registers certificate bound :
  collecting_check_indexed program parameters registers certificate = CollectingAccepted bound ->
  exists tables,
    collecting_index_tables_of_certificate certificate = Some tables /\
    machine_program_admitted program = true /\ local_machine_parameters_admitted parameters = true /\
    collecting_certificate_initial_ok program registers (collecting_table_certificate certificate tables) = true /\
    collecting_certificate_rows_ok program parameters (collecting_table_certificate certificate tables) = true /\
    check_count_indexed (collecting_finite_count_graph certificate) (collecting_finite_count_witness certificate) = true /\
    check_count_flow_indexed (collecting_finite_count_graph certificate) (collecting_finite_flow_graph certificate)
      (collecting_finite_projection certificate) = true /\
    count_flow_capacities (collecting_finite_count_graph certificate) (collecting_finite_count_witness certificate)
      (collecting_finite_flow_graph certificate) /\
    check_flow_indexed (collecting_finite_flow_graph certificate) (collecting_finite_flow_witness certificate) = true /\
    bound = flow_claimed (collecting_finite_flow_witness certificate).
Proof.
  unfold collecting_check_indexed,collecting_check_indexed_with_work.
  destruct (machine_program_admitted program && local_machine_parameters_admitted parameters &&
    collecting_finite_registers_admitb registers) eqn:Hadmit; [|discriminate].
  destruct (collecting_index_input_shape certificate); [|discriminate].
  destruct (collecting_index_tables_of_certificate certificate) as [tables|] eqn:Htables; [|discriminate].
  cbn zeta; cbn [fst].
  destruct (collecting_certificate_initial_ok program registers (collecting_table_certificate certificate tables) &&
    fst (collecting_indexed_rows_work program parameters certificate tables) &&
    fst (check_count_indexed_with_work (collecting_finite_count_graph certificate) (collecting_finite_count_witness certificate)) &&
    fst (check_count_flow_indexed_with_work (collecting_finite_count_graph certificate) (collecting_finite_flow_graph certificate)
      (collecting_finite_projection certificate)) && collecting_indexed_capacities certificate &&
    fst (check_flow_indexed_with_work (collecting_finite_flow_graph certificate) (collecting_finite_flow_witness certificate)))
    eqn:Hcheck; [|discriminate].
  intro Heq; inversion Heq; subst bound.
  apply andb_true_iff in Hadmit as [Hadmit Hr].
  apply andb_true_iff in Hadmit as [Hp Hm].
  apply andb_true_iff in Hcheck as [Hcheck Hflow].
  apply andb_true_iff in Hcheck as [Hcheck Hcaps].
  apply andb_true_iff in Hcheck as [Hcheck Hprojection].
  apply andb_true_iff in Hcheck as [Hcheck Hcount].
  apply andb_true_iff in Hcheck as [Hi Hrows].
  exists tables; repeat split; try assumption; try reflexivity.
  - eapply collecting_indexed_rows_refine; eauto using collecting_index_tables_correct.
  - now rewrite check_count_indexed_with_work_refines in Hcount.
  - exact (proj1 (collecting_indexed_capacities_checked _ Hcaps)).
  - exact (proj2 (collecting_indexed_capacities_checked _ Hcaps)).
  - now rewrite check_flow_indexed_with_work_refines in Hflow.
Qed.

Theorem collecting_indexed_completed_bound program parameters registers certificate bound before labels after :
  collecting_check_indexed program parameters registers certificate = CollectingAccepted bound ->
  collecting_initial_states program parameters registers before ->
  local_machine_path program parameters before labels after ->
  local_machine_terminal program after = true -> snd after <= bound.
Proof.
  intros Hcheck Hinitial Hpath Hterminal.
  destruct (collecting_indexed_accepted_components _ _ _ _ _ Hcheck)
    as [tables [Htables [Hp [Hm [Hi [Hrows [Hcount [Hprojection [Hcaps [Hflow ->]]]]]]]]]].
  set (semantic := collecting_table_certificate certificate tables) in *.
  destruct (collecting_certificate_initial_checked _ _ _ _ _ Hi Hinitial) as [Hentry Hrepresented].
  pose proof (collecting_certificate_execution_coverage _ _ _ Hrows) as Hcoverage.
  destruct (collecting_execution_prefix _ _ _ _ _ Hcoverage _ _ _ _ Hentry Hrepresented Hpath)
    as [node [counters [Hprefix [Hafter Hcharge]]]].
  assert (Hexit : count_flow_project (collecting_finite_projection certificate) node =
    flow_exit (collecting_finite_flow_graph certificate)).
  { destruct Hafter as [annotation [Hannotation Hgamma]].
    eapply collecting_graph_row_terminal; [|exact Hannotation|exact Hgamma|exact Hterminal].
    eapply collecting_graph_rows_checked; [exact Hrows|].
    eapply bounded_annotation_some; exact Hannotation. }
  pose proof (checked_count_flow_indexed_completed_bound _ _ _ _ _ _ _ _
    Hcount Hprojection Hflow Hcaps Hprefix Hexit) as Hbound.
  pose proof (local_machine_path_charge _ _ _ _ _ Hpath) as Htime.
  assert (Hclock : snd before = 0) by (destruct Hinitial as [concrete [_ ->]]; reflexivity).
  rewrite Hclock in Htime. cbn [semantic collecting_table_certificate
    collecting_certificate_flow_graph] in Hcharge. lra.
Qed.

Theorem collecting_indexed_accepted_sound program parameters registers certificate bound :
  collecting_check_indexed program parameters registers certificate = CollectingAccepted bound ->
  (forall before labels after, collecting_initial_states program parameters registers before ->
    local_machine_path program parameters before labels after -> local_machine_maximal program parameters after ->
    local_machine_terminal program after = true /\ snd after <= bound) /\
  (forall states labels, collecting_initial_states program parameters registers (states 0%nat) ->
    ~ (forall index, local_machine_step program parameters (states index) (labels index) (states (S index)))) /\
  (forall before, collecting_initial_states program parameters registers before ->
    exists labels after, local_machine_path program parameters before labels after /\
      local_machine_terminal program after = true /\ snd after <= bound).
Proof.
  intro Hcheck.
  destruct (collecting_indexed_accepted_components _ _ _ _ _ Hcheck)
    as [tables [_ [Hp [Hm _]]]].
  apply local_machine_parameters_admitted_spec in Hm.
  split.
  - intros before labels after Hinitial Hpath Hmaximal.
    assert (Hterminal : local_machine_terminal program after = true).
    { eapply local_machine_maximal_is_terminal; eauto using collecting_initial_state_wf. }
    split; [exact Hterminal|eapply collecting_indexed_completed_bound; eauto].
  - split.
    + intros states labels Hinitial; eapply local_machine_no_infinite_run;
        eauto using collecting_initial_state_wf.
    + intros before Hinitial.
      destruct (local_machine_terminal_path_exists program parameters Hp Hm before
        (collecting_initial_state_wf _ _ _ _ Hinitial)) as [labels [after [Hpath [Hterminal _]]]].
      exists labels,after; repeat split; try assumption.
      eapply collecting_indexed_completed_bound; eauto.
Qed.

Print Assumptions collecting_indexed_accepted_sound.

Lemma collecting_index_tables_invariants certificate tables :
  collecting_index_tables_of_certificate certificate = Some tables ->
  invariant_array_of_lists (collecting_finite_entry certificate)
    (collecting_finite_annotations certificate) (collecting_finite_coverage certificate) =
    Some (collecting_table_invariants tables).
Proof.
  unfold collecting_index_tables_of_certificate.
  destruct (collecting_index_input_shape certificate); [|discriminate].
  destruct (invariant_array_of_lists (collecting_finite_entry certificate)
    (collecting_finite_annotations certificate) (collecting_finite_coverage certificate))
    as [invariants|] eqn:Hi; [|discriminate].
  destruct (count_array_of_list None (map (@Some (list nat)) (collecting_finite_edges certificate)))
    as [references|]; [|discriminate].
  destruct (count_array_of_list None (map (@Some count_edge)
    (count_edges (collecting_finite_count_graph certificate)))) as [counts|]; [|discriminate].
  destruct (count_array_of_list (FlowEdge 0 0 0 0)
    (flow_edges (collecting_finite_flow_graph certificate))) as [flows|]; [|discriminate].
  destruct (count_array_of_list 0%nat (collecting_finite_projection certificate))
    as [projection|]; [|discriminate].
  intro Heq; inversion Heq; reflexivity.
Qed.

Lemma collecting_indexed_row_visits program parameters certificate tables source :
  (snd (collecting_indexed_row_work program parameters certificate tables source) <=
    annotation_coverage_slots (collecting_certificate_invariants
      (collecting_table_certificate certificate tables)) source)%nat.
Proof.
  unfold collecting_indexed_row_work,annotation_coverage_slots; cbn zeta.
  destruct (bounded_annotation _ source); [|cbn; lia].
  destruct (coverage_at _ source) as [refs|]; [|cbn; lia].
  destruct (invariant_array_lookup _ source) as [edges|]; [|cbn; lia].
  destruct (collecting_program_prepare _ _ _ _) as [outputs|reason]; [|cbn; lia].
  cbn [snd]; apply collecting_indexed_outputs_visits.
Qed.

Lemma collecting_indexed_row_exact program parameters certificate tables source :
  fst (collecting_indexed_row_work program parameters certificate tables source) = true ->
  snd (collecting_indexed_row_work program parameters certificate tables source) =
    annotation_coverage_slots (collecting_certificate_invariants
      (collecting_table_certificate certificate tables)) source.
Proof.
  unfold collecting_indexed_row_work,annotation_coverage_slots; cbn zeta.
  destruct (bounded_annotation _ source); [|discriminate].
  destruct (coverage_at _ source) as [refs|]; [|discriminate].
  destruct (invariant_array_lookup _ source) as [edges|]; [|discriminate].
  destruct (collecting_program_prepare _ _ _ _) as [outputs|reason]; [|discriminate].
  cbn [fst snd]. rewrite andb_true_iff; intros [_ Houtputs].
  now apply collecting_indexed_outputs_exact.
Qed.

Lemma collecting_scan_visit_bound {A} (check : A -> bool * nat) (cost : A -> nat) entries :
  (forall entry, In entry entries -> (snd (check entry) <= cost entry)%nat) ->
  (snd (count_scan_with_work check entries) <= fold_right Nat.add 0%nat (map cost entries))%nat.
Proof.
  induction entries as [|entry entries IH]; cbn; [lia|].
  intros Hcost; pose proof (Hcost entry ltac:(auto)) as Hhere.
  assert (Hrest : (snd (count_scan_with_work check entries) <=
    fold_right Nat.add 0%nat (map cost entries))%nat) by (apply IH; intros; apply Hcost; auto).
  lia.
Qed.

Lemma collecting_scan_visit_exact {A} (check : A -> bool * nat) (cost : A -> nat) entries :
  (forall entry, In entry entries -> fst (check entry) = true -> snd (check entry) = cost entry) ->
  fst (count_scan_with_work check entries) = true ->
  snd (count_scan_with_work check entries) = fold_right Nat.add 0%nat (map cost entries).
Proof.
  induction entries as [|entry entries IH]; cbn; [reflexivity|].
  intros Hcost Hcheck; apply andb_true_iff in Hcheck as [Hhere Hrest].
  rewrite (Hcost entry ltac:(auto) Hhere), IH; auto.
Qed.

Theorem collecting_indexed_rows_visit_bound program parameters certificate tables :
  collecting_index_tables_of_certificate certificate = Some tables ->
  fst (snd (collecting_indexed_rows_work program parameters certificate tables)) =
    List.length (collecting_finite_annotations certificate) /\
  (snd (snd (collecting_indexed_rows_work program parameters certificate tables)) <=
    invariant_list_coverage_slots (collecting_finite_coverage certificate))%nat.
Proof.
  intro Htables; pose proof (collecting_index_tables_invariants _ _ Htables) as Hi.
  destruct (invariant_array_of_lists_lengths _ _ _ Hi) as [Hlength _].
  pose proof (invariant_array_of_lists_slots _ _ _ Hi) as Hslots.
  unfold collecting_indexed_rows_work; cbn zeta; cbn [fst snd]; split; [exact Hlength|].
  rewrite <- Hslots. unfold invariant_array_coverage_slots,coverage_slots_for.
  apply collecting_scan_visit_bound; intros; apply collecting_indexed_row_visits.
Qed.

Theorem collecting_indexed_rows_visit_exact program parameters certificate tables :
  collecting_index_tables_of_certificate certificate = Some tables ->
  fst (collecting_indexed_rows_work program parameters certificate tables) = true ->
  snd (snd (collecting_indexed_rows_work program parameters certificate tables)) =
    invariant_list_coverage_slots (collecting_finite_coverage certificate).
Proof.
  intros Htables; pose proof (collecting_index_tables_invariants _ _ Htables) as Hi.
  pose proof (invariant_array_of_lists_slots _ _ _ Hi) as Hslots.
  unfold collecting_indexed_rows_work; cbn zeta; cbn [fst snd].
  rewrite andb_true_iff; intros [_ Hscan]. rewrite <- Hslots.
  unfold invariant_array_coverage_slots,coverage_slots_for.
  eapply collecting_scan_visit_exact; [|exact Hscan].
  intros; now apply collecting_indexed_row_exact.
Qed.

Definition collecting_indexed_total_work work :=
  (collecting_indexed_annotation_visits work + collecting_indexed_coverage_visits work +
   collecting_indexed_count_visits work + collecting_indexed_projection_visits work +
   collecting_indexed_flow_visits work)%nat.

(* This bound counts visits in the actual instrumented passes. It deliberately
   does not identify local semantic/domain operations with unit-cost steps,
   or hide dense counter columns inside graph size. Structural validation,
   table conversion and the sparse LP vertex scan are additional linear terms. *)
Definition collecting_indexed_visit_limit certificate :=
  (List.length (collecting_finite_annotations certificate) +
   invariant_list_coverage_slots (collecting_finite_coverage certificate) +
   count_array_obligations (collecting_finite_count_graph certificate) +
   count_flow_visits (collecting_finite_count_graph certificate) +
   flow_size (collecting_finite_flow_graph certificate))%nat.

Theorem collecting_indexed_work_bound program parameters registers certificate :
  (collecting_indexed_total_work (snd (collecting_check_indexed_with_work program parameters registers certificate))
    <= collecting_indexed_visit_limit certificate)%nat.
Proof.
  unfold collecting_check_indexed_with_work.
  destruct (machine_program_admitted program && local_machine_parameters_admitted parameters &&
    collecting_finite_registers_admitb registers); [|cbn; lia].
  destruct (collecting_index_input_shape certificate); [|cbn; lia].
  destruct (collecting_index_tables_of_certificate certificate) as [tables|] eqn:Htables; [|cbn; lia].
  cbn zeta; cbn [snd collecting_indexed_total_work collecting_indexed_annotation_visits
    collecting_indexed_coverage_visits collecting_indexed_count_visits
    collecting_indexed_projection_visits collecting_indexed_flow_visits].
  destruct (collecting_indexed_rows_visit_bound program parameters certificate tables Htables) as [Hannotations Hcoverage].
  pose proof (check_count_indexed_with_work_visit_bound
    (collecting_finite_count_graph certificate) (collecting_finite_count_witness certificate)) as Hcount.
  pose proof (check_count_flow_indexed_with_work_visit_bound
    (collecting_finite_count_graph certificate) (collecting_finite_flow_graph certificate)
    (collecting_finite_projection certificate)) as Hprojection.
  pose proof (check_flow_indexed_with_work_visit_bound
    (collecting_finite_flow_graph certificate) (collecting_finite_flow_witness certificate)) as Hflow.
  unfold collecting_indexed_visit_limit,collecting_indexed_total_work.
  cbn [collecting_indexed_annotation_visits collecting_indexed_coverage_visits
    collecting_indexed_count_visits collecting_indexed_projection_visits collecting_indexed_flow_visits]. lia.
Qed.

Print Assumptions collecting_indexed_work_bound.

Theorem collecting_indexed_accepted_visits program parameters registers certificate bound :
  collecting_check_indexed program parameters registers certificate = CollectingAccepted bound ->
  collecting_indexed_annotation_visits
    (snd (collecting_check_indexed_with_work program parameters registers certificate)) =
      List.length (collecting_finite_annotations certificate) /\
  collecting_indexed_coverage_visits
    (snd (collecting_check_indexed_with_work program parameters registers certificate)) =
      invariant_list_coverage_slots (collecting_finite_coverage certificate).
Proof.
  unfold collecting_check_indexed,collecting_check_indexed_with_work.
  destruct (machine_program_admitted program && local_machine_parameters_admitted parameters &&
    collecting_finite_registers_admitb registers); [|discriminate].
  destruct (collecting_index_input_shape certificate); [|discriminate].
  destruct (collecting_index_tables_of_certificate certificate) as [tables|] eqn:Htables; [|discriminate].
  cbn zeta; cbn [fst snd collecting_indexed_annotation_visits collecting_indexed_coverage_visits].
  destruct (collecting_certificate_initial_ok program registers (collecting_table_certificate certificate tables) &&
    fst (collecting_indexed_rows_work program parameters certificate tables) &&
    fst (check_count_indexed_with_work (collecting_finite_count_graph certificate) (collecting_finite_count_witness certificate)) &&
    fst (check_count_flow_indexed_with_work (collecting_finite_count_graph certificate) (collecting_finite_flow_graph certificate)
      (collecting_finite_projection certificate)) && collecting_indexed_capacities certificate &&
    fst (check_flow_indexed_with_work (collecting_finite_flow_graph certificate) (collecting_finite_flow_witness certificate)))
    eqn:Hcheck; [|discriminate].
  intro Haccepted.
  apply andb_true_iff in Hcheck as [Hcheck _].
  apply andb_true_iff in Hcheck as [Hcheck _].
  apply andb_true_iff in Hcheck as [Hcheck _].
  apply andb_true_iff in Hcheck as [Hcheck _].
  apply andb_true_iff in Hcheck as [_ Hrows].
  split.
  - exact (proj1 (collecting_indexed_rows_visit_bound program parameters certificate tables Htables)).
  - exact (collecting_indexed_rows_visit_exact program parameters certificate tables Htables Hrows).
Qed.

Print Assumptions collecting_indexed_accepted_visits.
