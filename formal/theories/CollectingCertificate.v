(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   The first complete semantic instance: typed straight-line numeric code,
   three pipeline slots, interval registers, collecting must-cache outcomes,
   and independently bounded local memory service. The supplied invariant,
   count graph and LP witnesses are all untrusted. This reference checker
   validates every kernel-derived successor once and accepts nonleast
   annotations. No producer, optimizer, TU or LR correctness premise occurs.

   This is a typed executable reference, not the format-3 byte decoder or
   the array-refined public --verify profile. List access costs are explicit.
   The admitted operational steps are completed logical rounds. Externally
   pending requests use the separate local_pending_service contract and its
   proved completion adapter in LocalMachineProgram. *)
From Stdlib Require Import List Bool Arith ZArith QArith Lia Lqa.
From WcetProof Require Import Word32 MachineInstructions MachineRoundCore
  MachineProgram Invariant Count CountFlow Flow CollectingFinite
  CollectingInvariant CollectingGraph CollectingExecution LocalMachineProgram.
Import ListNotations.
Local Open Scope Q_scope.

Record collecting_certificate := CollectingCertificate {
  collecting_certificate_invariants : invariant_evidence collecting_annotation;
  collecting_certificate_count_graph : count_graph;
  collecting_certificate_count_witness : count_witness;
  collecting_certificate_flow_graph : flow_graph;
  collecting_certificate_flow_witness : flow_witness;
  collecting_certificate_projection : list nat;
  collecting_certificate_edge_references : nat -> option (list nat)
}.
Definition collecting_certificate_bound certificate :=
  flow_claimed (collecting_certificate_flow_witness certificate).

Definition collecting_capacities_ok cg cw fg :=
  Nat.eqb (count_dimensions cg) (flow_size fg) &&
  forallb (fun index => Z.eqb (count_bound cw index)
    (flow_capacity (flow_edge_at fg index))) (seq 0 (flow_size fg)).

Lemma collecting_capacities_checked cg cw fg :
  collecting_capacities_ok cg cw fg = true -> count_flow_capacities cg cw fg.
Proof.
  unfold collecting_capacities_ok,count_flow_capacities.
  rewrite andb_true_iff,Nat.eqb_eq; intros [Hdimensions Hcapacities].
  split; [exact Hdimensions|]. intros index Hindex.
  apply Z.eqb_eq; apply forallb_forall with (x:=index) in Hcapacities; auto.
  apply in_seq; lia.
Qed.

Definition collecting_certificate_initial_ok program registers certificate :=
  let evidence := collecting_certificate_invariants certificate in
  existsb (Nat.eqb (entry_reference evidence))
    (count_entries (collecting_certificate_count_graph certificate)) &&
  match bounded_annotation evidence (entry_reference evidence) with
  | None => false
  | Some annotation => collecting_annotation_leb
      (collecting_initial_annotation program registers) annotation
  end.

Definition collecting_certificate_rows_ok program parameters certificate :=
  collecting_graph_rows_ok program parameters
    (collecting_certificate_invariants certificate)
    (collecting_certificate_count_graph certificate)
    (collecting_certificate_flow_graph certificate)
    (collecting_certificate_projection certificate)
    (collecting_certificate_edge_references certificate).

Definition check_collecting_certificate program parameters registers certificate :=
  machine_program_admitted program && local_machine_parameters_admitted parameters &&
  collecting_finite_registers_admitb registers &&
  collecting_certificate_initial_ok program registers certificate &&
  collecting_certificate_rows_ok program parameters certificate &&
  check_count (collecting_certificate_count_graph certificate)
    (collecting_certificate_count_witness certificate) &&
  check_count_flow (collecting_certificate_count_graph certificate)
    (collecting_certificate_flow_graph certificate) (collecting_certificate_projection certificate) &&
  collecting_capacities_ok (collecting_certificate_count_graph certificate)
    (collecting_certificate_count_witness certificate) (collecting_certificate_flow_graph certificate) &&
  check_flow (collecting_certificate_flow_graph certificate)
    (collecting_certificate_flow_witness certificate).

Lemma collecting_certificate_components program parameters registers certificate :
  check_collecting_certificate program parameters registers certificate = true ->
  machine_program_admitted program = true /\ local_machine_parameters_admitted parameters = true /\
  collecting_finite_registers_admitb registers = true /\
  collecting_certificate_initial_ok program registers certificate = true /\
  collecting_certificate_rows_ok program parameters certificate = true /\
  check_count (collecting_certificate_count_graph certificate)
    (collecting_certificate_count_witness certificate) = true /\
  check_count_flow (collecting_certificate_count_graph certificate)
    (collecting_certificate_flow_graph certificate) (collecting_certificate_projection certificate) = true /\
  count_flow_capacities (collecting_certificate_count_graph certificate)
    (collecting_certificate_count_witness certificate) (collecting_certificate_flow_graph certificate) /\
  check_flow (collecting_certificate_flow_graph certificate)
    (collecting_certificate_flow_witness certificate) = true.
Proof.
  unfold check_collecting_certificate; rewrite !andb_true_iff.
  intros [[[[[[[[Hp Hm] Hr] Hi] Hrows] Hc] Hcf] Hcaps] Hf].
  pose proof (collecting_capacities_checked _ _ _ Hcaps); tauto.
Qed.

Definition collecting_certificate_represented certificate node state :=
  exists annotation,
    bounded_annotation (collecting_certificate_invariants certificate) node = Some annotation /\
    collecting_annotation_gamma annotation state.

Lemma collecting_certificate_initial_checked program parameters registers certificate state :
  collecting_certificate_initial_ok program registers certificate = true ->
  collecting_initial_states program parameters registers state ->
  In (entry_reference (collecting_certificate_invariants certificate))
    (count_entries (collecting_certificate_count_graph certificate)) /\
  collecting_certificate_represented certificate
    (entry_reference (collecting_certificate_invariants certificate)) state.
Proof.
  unfold collecting_certificate_initial_ok; rewrite andb_true_iff.
  intros [Hentry Hinclude] Hinitial.
  apply existsb_exists in Hentry as [entry [Hin Heq]]. apply Nat.eqb_eq in Heq; subst entry.
  split; [exact Hin|].
  destruct (bounded_annotation (collecting_certificate_invariants certificate)
    (entry_reference (collecting_certificate_invariants certificate))) as [annotation|] eqn:Hannotation;
    [|discriminate].
  exists annotation; split; [exact Hannotation|].
  eapply collecting_annotation_leb_contains; [exact Hinclude|].
  eapply collecting_initial_annotation_contains; exact Hinitial.
Qed.

Theorem collecting_certificate_invariant_checked program parameters registers certificate :
  collecting_certificate_initial_ok program registers certificate = true ->
  collecting_certificate_rows_ok program parameters certificate = true ->
  check_invariant (collecting_invariant_operations program parameters registers) tt
    (collecting_certificate_invariants certificate) = true.
Proof.
  unfold collecting_certificate_initial_ok; rewrite andb_true_iff; intros [_ Hinitial] Hrows.
  unfold check_invariant.
  destruct (bounded_annotation (collecting_certificate_invariants certificate)
    (entry_reference (collecting_certificate_invariants certificate))) as [entry|] eqn:Hentry;
    [|discriminate].
  apply andb_true_iff; split; [exact Hinitial|].
  apply forallb_forall; intros node Hnode.
  apply in_seq in Hnode.
  eapply collecting_graph_row_refines_annotation.
  eapply collecting_graph_rows_checked; [exact Hrows|lia].
Qed.

Theorem collecting_certificate_execution_coverage program parameters certificate :
  collecting_certificate_rows_ok program parameters certificate = true ->
  collecting_execution_coverage (local_machine_step program parameters)
    (local_machine_delay parameters) (collecting_certificate_count_graph certificate)
    (collecting_certificate_flow_graph certificate) (collecting_certificate_represented certificate).
Proof.
  intro Hrows; constructor; intros node before label after [annotation [Hannotation Hgamma]] Hstep.
  pose proof (bounded_annotation_some _ _ Hannotation) as Hnode.
  pose proof (collecting_graph_rows_checked _ _ _ _ _ _ _ _ Hrows Hnode) as Hrow.
  destruct (collecting_graph_row_step _ _ _ _ _ _ _ _ _ _ _ _ Hrow Hannotation Hgamma Hstep)
    as [target [upper [edge [dimension [Hupper [Hafter [Hin [Hsource [Htarget [Hdimension [Hbound Hcharge]]]]]]]]]]].
  exists edge,dimension; split; [exact Hin|]. split; [exact Hsource|].
  split; [exact Hdimension|]. split; [exact Hbound|]. split; [|exact Hcharge].
  rewrite Htarget; exists upper; auto.
Qed.

Lemma collecting_initial_state_wf program parameters registers state :
  collecting_initial_states program parameters registers state ->
  local_machine_state_wf program parameters state.
Proof.
  intros [concrete [Hgamma ->]]. apply local_machine_initial_wf.
  unfold machine_round_file_admitted; apply forallb_forall; intros key _.
  specialize (Hgamma key). unfold interval_gamma in Hgamma.
  rewrite andb_true_iff,!Z.leb_le; tauto.
Qed.

Theorem collecting_certificate_completed_bound program parameters registers certificate before labels after :
  check_collecting_certificate program parameters registers certificate = true ->
  collecting_initial_states program parameters registers before ->
  local_machine_path program parameters before labels after ->
  local_machine_terminal program after = true ->
  snd after <= collecting_certificate_bound certificate.
Proof.
  intros Hcheck Hinitial Hpath Hterminal.
  destruct (collecting_certificate_components _ _ _ _ Hcheck)
    as [Hp [Hm [Hr [Hi [Hrows [Hc [Hcf [Hcaps Hf]]]]]]]].
  destruct (collecting_certificate_initial_checked _ _ _ _ _ Hi Hinitial) as [Hentry Hrepresented].
  pose proof (collecting_certificate_execution_coverage _ _ _ Hrows) as Hcoverage.
  assert (Hexit : forall node, collecting_certificate_represented certificate node after ->
    count_flow_project (collecting_certificate_projection certificate) node =
      flow_exit (collecting_certificate_flow_graph certificate)).
  { intros node [annotation [Hannotation Hgamma]].
    eapply collecting_graph_row_terminal; [|exact Hannotation|exact Hgamma|exact Hterminal].
    eapply collecting_graph_rows_checked; [exact Hrows|].
    eapply bounded_annotation_some; exact Hannotation. }
  pose proof (local_machine_path_charge _ _ _ _ _ Hpath) as Htime.
  assert (Hclock : snd before = 0).
  { destruct Hinitial as [concrete [_ ->]]; reflexivity. }
  rewrite Hclock in Htime.
  eapply collecting_execution_elapsed_bound; eauto; lra.
Qed.

Theorem collecting_certificate_maximal_bound program parameters registers certificate before labels after :
  check_collecting_certificate program parameters registers certificate = true ->
  collecting_initial_states program parameters registers before ->
  local_machine_path program parameters before labels after ->
  local_machine_maximal program parameters after ->
  local_machine_terminal program after = true /\ snd after <= collecting_certificate_bound certificate.
Proof.
  intros Hcheck Hinitial Hpath Hmaximal.
  destruct (collecting_certificate_components _ _ _ _ Hcheck) as [Hp [Hm _]].
  apply local_machine_parameters_admitted_spec in Hm.
  assert (Hterminal : local_machine_terminal program after = true).
  { eapply local_machine_maximal_is_terminal; eauto using collecting_initial_state_wf. }
  split; [exact Hterminal|]. eapply collecting_certificate_completed_bound; eauto.
Qed.

Theorem collecting_certificate_no_infinite_run program parameters registers certificate states labels :
  check_collecting_certificate program parameters registers certificate = true ->
  collecting_initial_states program parameters registers (states 0%nat) ->
  ~ (forall index, local_machine_step program parameters (states index) (labels index) (states (S index))).
Proof.
  intros Hcheck Hinitial.
  destruct (collecting_certificate_components _ _ _ _ Hcheck) as [Hp _].
  eapply local_machine_no_infinite_run; eauto using collecting_initial_state_wf.
Qed.

Theorem collecting_certificate_terminal_execution program parameters registers certificate before :
  check_collecting_certificate program parameters registers certificate = true ->
  collecting_initial_states program parameters registers before ->
  exists labels after, local_machine_path program parameters before labels after /\
    local_machine_terminal program after = true /\ snd after <= collecting_certificate_bound certificate.
Proof.
  intros Hcheck Hinitial.
  destruct (collecting_certificate_components _ _ _ _ Hcheck) as [Hp [Hm _]].
  apply local_machine_parameters_admitted_spec in Hm.
  destruct (local_machine_terminal_path_exists program parameters Hp Hm before
    (collecting_initial_state_wf _ _ _ _ Hinitial)) as [labels [after [Hpath [Hterminal _]]]].
  exists labels,after; split; [exact Hpath|]. split; [exact Hterminal|].
  eapply collecting_certificate_completed_bound; eauto.
Qed.

Inductive collecting_check_result :=
| CollectingAccepted (bound : Q)
| CollectingInvalidEvidence
| CollectingUnknown.
Definition collecting_check program parameters registers certificate :=
  if machine_program_admitted program && local_machine_parameters_admitted parameters
    && collecting_finite_registers_admitb registers then
    if check_collecting_certificate program parameters registers certificate
    then CollectingAccepted (collecting_certificate_bound certificate)
    else CollectingInvalidEvidence
  else CollectingUnknown.

Theorem collecting_accepted_sound program parameters registers certificate bound :
  collecting_check program parameters registers certificate = CollectingAccepted bound ->
  (forall before labels after, collecting_initial_states program parameters registers before ->
    local_machine_path program parameters before labels after ->
    local_machine_maximal program parameters after ->
    local_machine_terminal program after = true /\ snd after <= bound) /\
  (forall states labels, collecting_initial_states program parameters registers (states 0%nat) ->
    ~ (forall index, local_machine_step program parameters (states index) (labels index) (states (S index)))) /\
  (forall before, collecting_initial_states program parameters registers before ->
    exists labels after, local_machine_path program parameters before labels after /\
      local_machine_terminal program after = true /\ snd after <= bound).
Proof.
  unfold collecting_check.
  destruct (machine_program_admitted program && local_machine_parameters_admitted parameters &&
    collecting_finite_registers_admitb registers); [|discriminate].
  destruct (check_collecting_certificate program parameters registers certificate) eqn:Hcheck;
    [|discriminate]. intros H; inversion H; subst bound.
  split; [intros; eapply collecting_certificate_maximal_bound; eauto|].
  split; intros; [eapply collecting_certificate_no_infinite_run|eapply collecting_certificate_terminal_execution]; eauto.
Qed.

Print Assumptions collecting_certificate_execution_coverage.
Print Assumptions collecting_certificate_maximal_bound.
Print Assumptions collecting_accepted_sound.
