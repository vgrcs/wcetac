(* SPDX-License-Identifier: BSD-3-Clause
   Capacity reconstruction from architectural counts, for the common finite
   numeric profile. Old graph-counter rows and supplied capacities are unused. *)
From Stdlib Require Import List ZArith QArith Bool Lia Lqa.
From WcetProof Require Import LocalRoundTiming Invariant Count CountFlow Flow CountTraversalBound
 MachineProgram MachineRoundCore LocalMachineProgram LocalMachineSequential
 CollectingFinite CollectingInvariant CollectingInputWire CollectingGraph CollectingExecution
 CollectingCertificate CollectingFiniteCertificate CollectingByteConsumer
 AssemblyTimingBridge AssemblyTimingCertificate AssemblyRoundCapacity.
Import ListNotations.
Local Open Scope Q_scope.
Definition assembly_capacity_graph upper graph := FlowGraph (flow_vertices graph) (flow_entry graph) (flow_exit graph)
 (map (fun edge=>FlowEdge (flow_source edge) (flow_target edge) (5*upper)%Z (flow_cost edge)) (flow_edges graph)).
Lemma assembly_capacity_graph_bound upper graph i : (i<flow_size (assembly_capacity_graph upper graph))%nat ->
 flow_capacity (flow_edge_at (assembly_capacity_graph upper graph) i)=(5*upper)%Z.
Proof.
 intro Hi; unfold flow_edge_at.
 assert (Hin : In (nth i (flow_edges (assembly_capacity_graph upper graph)) (FlowEdge 0 0 0 0))
   (flow_edges (assembly_capacity_graph upper graph))).
 { apply nth_In; exact Hi. }
 cbn in *; apply in_map_iff in Hin as [edge [He _]]. rewrite <- He; reflexivity.
Qed.
Definition assembly_capacity_certificate counts evidence :=
 let old := collecting_finite_certificate_meaning evidence in
 CollectingCertificate (collecting_certificate_invariants old) (collecting_certificate_count_graph old)
 (CountWitness [] []) (assembly_capacity_graph (timing_count_upper counts) (collecting_certificate_flow_graph old))
 (collecting_certificate_flow_witness old) (collecting_certificate_projection old)
 (collecting_certificate_edge_references old).
Definition assembly_capacity_local_check input certificate :=
 collecting_certificate_initial_ok (collecting_input_program input) (collecting_input_registers input) certificate &&
 collecting_certificate_rows_ok (collecting_input_program input) (collecting_input_parameters input) certificate &&
 check_count_flow (collecting_certificate_count_graph certificate) (collecting_certificate_flow_graph certificate)
   (collecting_certificate_projection certificate) &&
 check_flow (collecting_certificate_flow_graph certificate) (collecting_certificate_flow_witness certificate).
Definition assembly_capacity_check input counts evidence :=
 if collecting_input_admitted input && timing_order_supported (collecting_input_program input)
 then if timing_count_check input counts && timing_sites_complete (collecting_input_program input) (timing_count_sites counts) &&
   collecting_finite_certificate_shape evidence &&
   assembly_capacity_local_check input (assembly_capacity_certificate counts evidence)
 then CollectingAccepted (collecting_certificate_bound (assembly_capacity_certificate counts evidence))
 else CollectingInvalidEvidence
 else CollectingUnknown.
Theorem assembly_capacity_completed input counts evidence before labels after :
 collecting_input_admitted input=true -> timing_order_supported (collecting_input_program input)=true ->
 timing_count_check input counts=true -> timing_sites_complete (collecting_input_program input) (timing_count_sites counts)=true ->
 assembly_capacity_local_check input (assembly_capacity_certificate counts evidence)=true ->
 collecting_initial_states (collecting_input_program input) (collecting_input_parameters input) (collecting_input_registers input) before ->
 local_machine_path (collecting_input_program input) (collecting_input_parameters input) before labels after ->
 local_machine_terminal (collecting_input_program input) after=true ->
 snd after<=collecting_certificate_bound (assembly_capacity_certificate counts evidence).
Proof.
 intros Hadmit Hsupport Hcounts Hsites Hcheck Hinitial Hpath Hterminal.
 pose proof Hinitial as Hstart; destruct Hstart as [registers [Hregs ->]].
 pose proof (timing_assembly_round_capacity _ _ _ _ _ Hadmit Hsupport Hcounts Hsites Hregs Hpath Hterminal) as Hlength.
 set (certificate:=assembly_capacity_certificate counts evidence) in *.
 unfold assembly_capacity_local_check in Hcheck; rewrite !andb_true_iff in Hcheck.
 destruct Hcheck as [[[Hi Hrows] Hprojection] Hflow].
 destruct (collecting_certificate_initial_checked _ _ _ _ _ Hi Hinitial) as [Hentry Hrepresented].
 pose proof (collecting_certificate_execution_coverage _ _ _ Hrows) as Hcoverage.
 destruct (collecting_execution_prefix _ _ _ _ _ Hcoverage _ _ _ _ Hentry Hrepresented Hpath)
  as [node [c [Hprefix [Hafter Hcharge]]]].
 assert (Hexit : count_flow_project (collecting_certificate_projection certificate) node =
   flow_exit (collecting_certificate_flow_graph certificate)).
 { destruct Hafter as [a [Ha Hg]].
   eapply collecting_graph_row_terminal; [|exact Ha|exact Hg|exact Hterminal].
   eapply collecting_graph_rows_checked; [exact Hrows|]. eapply bounded_annotation_some; exact Ha. }
 assert (Hcost : count_flow_charge (collecting_certificate_flow_graph certificate) c <=
   flow_claimed (collecting_certificate_flow_witness certificate)).
 { eapply count_flow_length_bound; [exact Hprojection|exact Hflow|exact Hprefix|exact Hexit|exact Hlength|].
   intros i Hi'; change ((5*timing_count_upper counts)%Z <=
    flow_capacity (flow_edge_at (assembly_capacity_graph (timing_count_upper counts)
      (collecting_finite_flow_graph evidence)) i))%Z.
   rewrite assembly_capacity_graph_bound by exact Hi'; lia. }
 pose proof (local_machine_path_charge _ _ _ _ _ Hpath) as Htime.
 change (snd after-0<=local_round_charge_sum (local_machine_delay (collecting_input_parameters input)) labels) in Htime.
 unfold collecting_certificate_bound; lra.
Qed.
Theorem assembly_capacity_check_sound input counts evidence bound :
 assembly_capacity_check input counts evidence=CollectingAccepted bound ->
 collecting_input_execution_bound input bound.
Proof.
 unfold assembly_capacity_check.
 destruct (collecting_input_admitted input && timing_order_supported (collecting_input_program input)) eqn:Ha; [|discriminate].
 apply andb_true_iff in Ha as [Hadmit Hsupported].
 destruct (timing_count_check input counts && timing_sites_complete (collecting_input_program input) (timing_count_sites counts) &&
 collecting_finite_certificate_shape evidence && assembly_capacity_local_check input (assembly_capacity_certificate counts evidence)) eqn:Hc;
 [|discriminate]. intro H; inversion H; subst bound.
 rewrite !andb_true_iff in Hc; destruct Hc as [[[Hcounts Hsites] Hshape] Hlocal].
 pose proof Hadmit as Hparts; unfold collecting_input_admitted in Hparts; rewrite !andb_true_iff in Hparts.
 destruct Hparts as [[Hp Hparameters] Hr]; apply local_machine_parameters_admitted_spec in Hparameters.
 split.
 - intros before labels after Hi Hpath Hmax.
   assert (Ht : local_machine_terminal (collecting_input_program input) after=true).
   { eapply local_machine_maximal_is_terminal; eauto using collecting_initial_state_wf. }
   split; [exact Ht|]. eapply assembly_capacity_completed; eauto.
 - split.
   + intros states labels Hi. eapply local_machine_no_infinite_run; eauto using collecting_initial_state_wf.
   + intros before Hi.
     destruct (local_machine_terminal_path_exists _ _ Hp Hparameters _
       (collecting_initial_state_wf _ _ _ _ Hi)) as [labels [after [Hpath [Ht Hlen]]]].
     exists labels,after; split; [exact Hpath|]. split; [exact Ht|].
     eapply assembly_capacity_completed; eauto.
Qed.

Definition assembly_capacity_source_check source model counts evidence :=
 match CollectingAssemblyConsumer.collecting_assembly_decode_inputs source model with
 | NumericInputWire.NumericInputDecoded input => assembly_capacity_check input counts evidence
 | NumericInputWire.NumericInputInvalid => CollectingInvalidEvidence
 | NumericInputWire.NumericInputUnsupported => CollectingUnknown end.
Theorem assembly_capacity_source_sound source model counts evidence bound :
 assembly_capacity_source_check source model counts evidence=CollectingAccepted bound ->
 exists input, CollectingAssemblyConsumer.collecting_assembly_input_meaning source model input /\
 collecting_input_execution_bound input bound.
Proof.
 unfold assembly_capacity_source_check.
 destruct (CollectingAssemblyConsumer.collecting_assembly_decode_inputs source model) as [input| |] eqn:Hinput;
 try discriminate. intro H; exists input; split.
 - now apply CollectingAssemblyConsumer.collecting_assembly_decode_sound in Hinput as [Hinput _].
 - now apply assembly_capacity_check_sound in H.
Qed.
