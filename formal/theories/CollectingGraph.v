(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Bind kernel-derived numeric successors to count edges and conservative
   flow costs. Coverage and edge references are checked positionally against
   every derived alternative. Extra count edges may overapproximate behavior;
   omitted alternatives, wrong endpoints and understated charges cannot pass.
   Integer flow costs are supplied bounds on rational round charges, not an
   assumption that the local service delay is integral. List indexed access
   is a reference implementation, with its cost accounted separately. *)
From Stdlib Require Import List Bool Arith ZArith QArith Lia Lqa.
From WcetProof Require Import Invariant Count CountFlow Flow
  MachineRoundCore MachineProgram CollectingSlots CollectingFinite
  CollectingTimedRound CollectingProgram CollectingInvariant LocalMachineProgram
  LocalRoundTiming.
Import ListNotations.
Local Open Scope Q_scope.

Definition collecting_graph_output_ok program parameters
    (evidence : invariant_evidence collecting_annotation) (cg : count_graph) (fg : flow_graph)
    source (output : collecting_timed_output) target edge_reference :=
  match bounded_annotation evidence target, nth_error (count_edges cg) edge_reference with
  | Some upper, Some edge =>
      match count_dimension edge with
      | Some dimension =>
          count_valid_edge cg edge &&
          Nat.eqb (count_source edge) source && Nat.eqb (count_target edge) target &&
          Nat.ltb dimension (flow_size fg) &&
          collecting_annotation_leb
            (collecting_annotation_reify program (collecting_timed_after output)) upper &&
          Qle_bool
            (local_round_charge (local_machine_delay parameters) (collecting_timed_output_label output))
            (inject_Z (flow_cost (flow_edge_at fg dimension)))
      | None => false end
  | _, _ => false end.

Theorem collecting_graph_output_checked program parameters evidence cg fg source output target reference :
  collecting_graph_output_ok program parameters evidence cg fg source output target reference = true ->
  exists upper edge dimension,
    bounded_annotation evidence target = Some upper /\
    In edge (count_edges cg) /\ count_source edge = source /\ count_target edge = target /\
    count_dimension edge = Some dimension /\ (dimension < flow_size fg)%nat /\
    collecting_annotation_leb
      (collecting_annotation_reify program (collecting_timed_after output)) upper = true /\
    local_round_charge (local_machine_delay parameters) (collecting_timed_output_label output) <=
      inject_Z (flow_cost (flow_edge_at fg dimension)).
Proof.
  unfold collecting_graph_output_ok.
  destruct (bounded_annotation evidence target) as [upper|] eqn:Hupper; [|discriminate].
  destruct (nth_error (count_edges cg) reference) as [edge|] eqn:Hedge; [|discriminate].
  destruct (count_dimension edge) as [dimension|] eqn:Hdimension; [|discriminate].
  rewrite !andb_true_iff, !Nat.eqb_eq, Nat.ltb_lt, Qle_bool_iff.
  intros [[[[[_ Hsource] Htarget] Hbound] Hincluded] Hcost].
  exists upper,edge,dimension. repeat split; try assumption.
  eapply nth_error_In; exact Hedge.
Qed.

Fixpoint collecting_graph_outputs_ok program parameters evidence cg fg source
    (outputs : list collecting_timed_output) (references : list (option nat))
    (edge_references : list nat) :=
  match outputs, references, edge_references with
  | [], [], [] => true
  | output :: outputs', Some target :: references', edge :: edges' =>
      collecting_graph_output_ok program parameters evidence cg fg source output target edge &&
      collecting_graph_outputs_ok program parameters evidence cg fg source outputs' references' edges'
  | _, _, _ => false end.

Lemma collecting_graph_outputs_selected program parameters evidence cg fg source outputs refs edges output :
  collecting_graph_outputs_ok program parameters evidence cg fg source outputs refs edges = true ->
  In output outputs ->
  exists target reference,
    collecting_graph_output_ok program parameters evidence cg fg source output target reference = true.
Proof.
  revert refs edges. induction outputs as [|head tail IH];
    intros refs edges Hcheck Hin; [contradiction|].
  destruct refs as [|[target|] refs], edges as [|edge edges]; simpl in Hcheck; try discriminate.
  apply andb_true_iff in Hcheck as [Hhead Htail].
  destruct Hin as [<-|Hin]; [eauto|]. eapply IH; eauto.
Qed.

Lemma collecting_graph_outputs_lengths program parameters evidence cg fg source outputs refs edges :
  collecting_graph_outputs_ok program parameters evidence cg fg source outputs refs edges = true ->
  length outputs = length refs /\ length outputs = length edges.
Proof.
  revert refs edges. induction outputs as [|head tail IH];
    intros refs edges Hcheck; destruct refs as [|[target|] refs], edges as [|edge edges];
    simpl in *; try discriminate; auto.
  apply andb_true_iff in Hcheck as [_ Htail].
  destruct (IH _ _ Htail); auto.
Qed.

Lemma collecting_graph_outputs_coverage program parameters evidence cg fg source outputs refs edges :
  collecting_graph_outputs_ok program parameters evidence cg fg source outputs refs edges = true ->
  check_coverage collecting_annotation_leb evidence
    (map (fun output => Some (collecting_annotation_reify program (collecting_timed_after output))) outputs)
    refs = true.
Proof.
  revert refs edges. induction outputs as [|head tail IH];
    intros refs edges Hcheck; destruct refs as [|[target|] refs], edges as [|edge edges];
    simpl in *; try discriminate; auto.
  apply andb_true_iff in Hcheck as [Hhead Htail].
  destruct (collecting_graph_output_checked _ _ _ _ _ _ _ _ _ Hhead)
    as [upper [actual [dimension [Hupper [_ [_ [_ [_ [_ [Hincluded _]]]]]]]]]].
  rewrite Hupper,Hincluded; simpl. eapply IH; exact Htail.
Qed.

Definition collecting_graph_row_ok program parameters evidence cg fg projection
    (edge_references_at : nat -> option (list nat)) source :=
  match bounded_annotation evidence source, coverage_at evidence source, edge_references_at source with
  | Some annotation, Some refs, Some edges =>
      collecting_annotation_admitb program parameters annotation &&
      match collecting_program_prepare program (local_machine_bridge_parameters parameters)
        (local_machine_delay parameters) (collecting_annotation_meaning annotation) with
      | RoundCoreUnknown _ => false
      | RoundCoreSuccess outputs =>
          (if collecting_program_terminal program (fst (collecting_annotation_meaning annotation))
           then Nat.eqb (count_flow_project projection source) (flow_exit fg) else true) &&
          collecting_graph_outputs_ok program parameters evidence cg fg source outputs refs edges
      end
  | _, _, _ => false end.

Lemma collecting_graph_row_components program parameters evidence cg fg projection edge_references_at
    source annotation :
  collecting_graph_row_ok program parameters evidence cg fg projection edge_references_at source = true ->
  bounded_annotation evidence source = Some annotation ->
  exists outputs refs edges,
    collecting_program_prepare program (local_machine_bridge_parameters parameters)
      (local_machine_delay parameters) (collecting_annotation_meaning annotation) = RoundCoreSuccess outputs /\
    collecting_graph_outputs_ok program parameters evidence cg fg source outputs refs edges = true /\
    (collecting_program_terminal program (fst (collecting_annotation_meaning annotation)) = true ->
      count_flow_project projection source = flow_exit fg).
Proof.
  unfold collecting_graph_row_ok. intros Hrow Hannotation. rewrite Hannotation in Hrow.
  destruct (coverage_at evidence source) as [refs|] eqn:Hrefs; [|discriminate].
  destruct (edge_references_at source) as [edges|] eqn:Hedges; [|discriminate].
  apply andb_true_iff in Hrow as [_ Hrow].
  destruct (collecting_program_prepare program (local_machine_bridge_parameters parameters)
    (local_machine_delay parameters) (collecting_annotation_meaning annotation))
    as [outputs|reason] eqn:Houtputs; [|discriminate].
  apply andb_true_iff in Hrow as [Hexit Hchecked].
  exists outputs,refs,edges; repeat split; try assumption.
  intros Hterminal; rewrite Hterminal in Hexit. now apply Nat.eqb_eq in Hexit.
Qed.

Theorem collecting_graph_row_step program parameters evidence cg fg projection edge_references_at
    source annotation before label after :
  collecting_graph_row_ok program parameters evidence cg fg projection edge_references_at source = true ->
  bounded_annotation evidence source = Some annotation ->
  collecting_annotation_gamma annotation before -> local_machine_step program parameters before label after ->
  exists target upper edge dimension,
    bounded_annotation evidence target = Some upper /\ collecting_annotation_gamma upper after /\
    In edge (count_edges cg) /\ count_source edge = source /\ count_target edge = target /\
    count_dimension edge = Some dimension /\ (dimension < flow_size fg)%nat /\
    local_round_charge (local_machine_delay parameters) label <=
      inject_Z (flow_cost (flow_edge_at fg dimension)).
Proof.
  intros Hrow Hannotation Hgamma Hstep.
  destruct (collecting_graph_row_components _ _ _ _ _ _ _ _ _ Hrow Hannotation)
    as [outputs [refs [edges [Houtputs [Hchecked Hterminal]]]]].
  destruct (collecting_program_prepare_contains _ _ _ _ _ _ _ _ Hgamma Houtputs Hstep)
    as [output [Hin [Hlabel Hafter]]].
  destruct (collecting_graph_outputs_selected _ _ _ _ _ _ _ _ _ _ Hchecked Hin)
    as [target [reference Houtput]].
  destruct (collecting_graph_output_checked _ _ _ _ _ _ _ _ _ Houtput)
    as [upper [edge [dimension [Hupper [Hedge [Hsource [Htarget [Hdimension [Hbound [Hincluded Hcost]]]]]]]]]].
  assert (Hcovered : collecting_annotation_gamma upper after).
  { eapply collecting_annotation_leb_contains; [exact Hincluded|].
    now apply collecting_annotation_reify_contains. }
  exists target,upper,edge,dimension. split; [exact Hupper|].
  split; [exact Hcovered|]. repeat split; try assumption.
  now rewrite <- Hlabel.
Qed.

Theorem collecting_graph_row_terminal program parameters evidence cg fg projection edge_references_at
    source annotation state :
  collecting_graph_row_ok program parameters evidence cg fg projection edge_references_at source = true ->
  bounded_annotation evidence source = Some annotation ->
  collecting_annotation_gamma annotation state -> local_machine_terminal program state = true ->
  count_flow_project projection source = flow_exit fg.
Proof.
  intros Hrow Hannotation Hgamma Hterminal.
  destruct (collecting_graph_row_components _ _ _ _ _ _ _ _ _ Hrow Hannotation)
    as [outputs [refs [edges [_ [_ Hexit]]]]].
  apply Hexit. rewrite (collecting_program_terminal_same _ _ _ (proj1 Hgamma)). exact Hterminal.
Qed.

Definition collecting_graph_rows_ok program parameters evidence cg fg projection edge_references_at :=
  Nat.eqb (annotation_count evidence) (count_nodes cg) &&
  forallb (collecting_graph_row_ok program parameters evidence cg fg projection edge_references_at)
    (seq 0 (annotation_count evidence)).

Theorem collecting_graph_rows_checked program parameters evidence cg fg projection edge_references_at source :
  collecting_graph_rows_ok program parameters evidence cg fg projection edge_references_at = true ->
  (source < annotation_count evidence)%nat ->
  collecting_graph_row_ok program parameters evidence cg fg projection edge_references_at source = true.
Proof.
  unfold collecting_graph_rows_ok. rewrite andb_true_iff. intros [_ Hrows] Hsource.
  apply forallb_forall with (x:=source) in Hrows; [exact Hrows|]. apply in_seq; lia.
Qed.

Theorem collecting_graph_row_refines_annotation program parameters registers evidence cg fg projection
    edge_references_at source :
  collecting_graph_row_ok program parameters evidence cg fg projection edge_references_at source = true ->
  check_annotation (collecting_invariant_operations program parameters registers) tt evidence source = true.
Proof.
  unfold collecting_graph_row_ok,check_annotation.
  cbn [collecting_invariant_operations annotation_admitted derived_successors annotation_included].
  destruct (bounded_annotation evidence source) as [annotation|] eqn:Hannotation; [|discriminate].
  destruct (coverage_at evidence source) as [refs|] eqn:Hrefs; [|discriminate].
  destruct (edge_references_at source) as [edges|] eqn:Hedges; [|discriminate].
  rewrite andb_true_iff. intros [Hadmit Hrow]. rewrite Hadmit; simpl.
  unfold collecting_annotation_successors.
  destruct (collecting_program_prepare program (local_machine_bridge_parameters parameters)
    (local_machine_delay parameters) (collecting_annotation_meaning annotation))
    as [outputs|reason] eqn:Houtputs; [|discriminate].
  apply andb_true_iff in Hrow as [_ Hchecked].
  eapply collecting_graph_outputs_coverage; exact Hchecked.
Qed.

Print Assumptions collecting_graph_row_step.
Print Assumptions collecting_graph_row_terminal.
Print Assumptions collecting_graph_rows_checked.
Print Assumptions collecting_graph_row_refines_annotation.
