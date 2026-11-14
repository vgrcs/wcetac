(* SPDX-License-Identifier: BSD-3-Clause
   Finite callback-free CFG inputs and evidence. Reference list indexing is
   explicit; this boundary makes no constant-time access or byte-decoding claim. *)
From Stdlib Require Import List Bool Arith ZArith QArith.
From WcetProof Require Import RegisterIdentity Word32 MachineRoundCore MachineInstructions
 AssemblyValues AssemblyValueSemantics AssemblyOrderValues AssemblyOrderSemantics AssemblyOrderImage
 CollectingFinite Invariant InvariantArray InvariantLookup FiniteTable Flow LocalMachineProgram CfgLocalClosure CfgInputAdmission CfgInputBound CfgIndexedBound.
Import ListNotations.
Record cfg_finite_value := CfgFiniteValue {
 cfg_value_pc : Z; cfg_value_registers : list signed_interval; cfg_value_zero : bool;
 cfg_value_signed : option bool; cfg_value_unsigned : option bool
}.
Definition cfg_finite_value_meaning value :=
 cfg_input_value (cfg_value_registers value) (cfg_value_pc value) (cfg_value_zero value)
 (cfg_value_signed value) (cfg_value_unsigned value).
Definition cfg_finite_value_admitted value := collecting_finite_registers_admitb (cfg_value_registers value).
Record cfg_finite_input := CfgFiniteInput {
 cfg_input_code : list (Z*order_instruction);
 cfg_input_parameters : local_machine_parameters;
 cfg_input_exit : Z;
 cfg_input_region : cfg_finite_value
}.
Definition cfg_finite_model input := local_machine_bridge_parameters (cfg_input_parameters input).
Definition cfg_finite_problem input :=
 let region:=cfg_input_region input in
 cfg_input_problem (cfg_input_code input) (cfg_finite_model input) (cfg_input_exit input)
 (cfg_value_registers region) (cfg_value_pc region) (cfg_value_zero region)
 (cfg_value_signed region) (cfg_value_unsigned region).
Record cfg_finite_certificate := CfgFiniteCertificate {
 cfg_certificate_entry : nat;
 cfg_certificate_annotations : list (cfg_finite_value*collecting_finite_core);
 cfg_certificate_coverage : list (list (option nat));
 cfg_certificate_dimensions : list (list nat);
 cfg_certificate_projection : list nat;
 cfg_certificate_value_initial : cfg_finite_value;
 cfg_certificate_value_rows : list cfg_finite_value;
 cfg_certificate_value_entry : nat;
 cfg_certificate_value_coverage : list (list (option nat));
 cfg_certificate_sites : list Z;
 cfg_certificate_terms : list (register_name*Z);
 cfg_certificate_offsets : list (Z*Z);
 cfg_certificate_upper : Z;
 cfg_certificate_ranks : list (Z*Z);
 cfg_certificate_rank_cap : Z;
 cfg_certificate_flow : flow_graph;
 cfg_certificate_lp : flow_witness
}.
Definition cfg_finite_annotations certificate :=
 map (fun a=>(cfg_finite_value_meaning (fst a),snd a)) (cfg_certificate_annotations certificate).
Definition cfg_finite_evidence certificate : invariant_evidence cfg_annotation :=
 {| annotation_count:=length (cfg_certificate_annotations certificate);
 entry_reference:=cfg_certificate_entry certificate;
 annotation_at:=nth_error (cfg_finite_annotations certificate);
 coverage_at:=nth_error (cfg_certificate_coverage certificate) |}.
Definition cfg_finite_projection certificate index := nth index (cfg_certificate_projection certificate) 0%nat.
Definition cfg_finite_dimensions certificate := nth_error (cfg_certificate_dimensions certificate).
Definition cfg_finite_shape input certificate :=
 let size:=length (cfg_certificate_annotations certificate) in
 Nat.eqb (length (cfg_certificate_coverage certificate)) size &&
 Nat.eqb (length (cfg_certificate_dimensions certificate)) size &&
 Nat.eqb (length (cfg_certificate_projection certificate)) size &&
 Nat.ltb (cfg_certificate_entry certificate) size &&
 forallb (fun a=>cfg_finite_value_admitted (fst a)) (cfg_certificate_annotations certificate) &&
 cfg_finite_value_admitted (cfg_input_region input) &&
 cfg_finite_value_admitted (cfg_certificate_value_initial certificate) &&
 forallb cfg_finite_value_admitted (cfg_certificate_value_rows certificate) &&
 local_machine_parameters_admitted (cfg_input_parameters input).
Definition cfg_finite_typed_check input certificate :=
 let region:=cfg_input_region input in
 cfg_input_bound_check (cfg_input_code input) (cfg_finite_model input) (cfg_input_exit input)
 (cfg_value_registers region) (cfg_value_pc region) (cfg_value_zero region)
 (cfg_value_signed region) (cfg_value_unsigned region)
 (cfg_finite_evidence certificate) (local_machine_delay (cfg_input_parameters input))
 (cfg_certificate_flow certificate) (cfg_certificate_lp certificate)
 (cfg_finite_projection certificate) (cfg_finite_dimensions certificate)
 (cfg_finite_value_meaning (cfg_certificate_value_initial certificate))
 (map cfg_finite_value_meaning (cfg_certificate_value_rows certificate))
 (cfg_certificate_sites certificate) (cfg_certificate_terms certificate) (cfg_certificate_offsets certificate)
 (cfg_certificate_upper certificate) (cfg_certificate_ranks certificate) (cfg_certificate_rank_cap certificate).
Definition cfg_finite_indexed_check_with input certificate evidence project dimensions :=
 let region:=cfg_input_region input in
 cfg_input_indexed_bound_check (cfg_input_code input) (cfg_finite_model input) (cfg_input_exit input)
 (cfg_value_registers region) (cfg_value_pc region) (cfg_value_zero region)
 (cfg_value_signed region) (cfg_value_unsigned region)
 evidence (local_machine_delay (cfg_input_parameters input))
 (cfg_certificate_flow certificate) (cfg_certificate_lp certificate)
 project dimensions
 (cfg_finite_value_meaning (cfg_certificate_value_initial certificate))
 (map cfg_finite_value_meaning (cfg_certificate_value_rows certificate))
 (cfg_certificate_value_entry certificate) (cfg_certificate_value_coverage certificate)
 (cfg_certificate_sites certificate) (cfg_certificate_terms certificate) (cfg_certificate_offsets certificate)
 (cfg_certificate_upper certificate) (cfg_certificate_ranks certificate) (cfg_certificate_rank_cap certificate).
Definition cfg_finite_arrays certificate :=
 invariant_array_of_lists (cfg_certificate_entry certificate) (cfg_finite_annotations certificate)
 (cfg_certificate_coverage certificate).
Lemma cfg_finite_arrays_lookup certificate arrays :
 cfg_finite_arrays certificate=Some arrays ->
 invariant_lookup_equiv (invariant_array_evidence arrays) (cfg_finite_evidence certificate).
Proof.
 intro H. pose proof (@invariant_array_of_lists_parts cfg_annotation _ _ _ _ H) as [He _].
 pose proof (@invariant_array_of_lists_lengths cfg_annotation _ _ _ _ H) as [Hn _].
 constructor.
 - change (CountArray.count_array_length (invariant_array_annotations arrays)=length (cfg_certificate_annotations certificate)).
   transitivity (length (cfg_finite_annotations certificate)); [exact Hn|].
   unfold cfg_finite_annotations; apply length_map.
 - exact He.
 - intro i. transitivity (nth_error (cfg_finite_annotations certificate) i).
   + exact (@invariant_array_of_lists_annotation cfg_annotation _ _ _ _ i H).
   +
   change (nth_error (cfg_finite_annotations certificate) i=
   if Nat.ltb i (length (cfg_certificate_annotations certificate)) then nth_error (cfg_finite_annotations certificate) i else None).
   destruct (Nat.ltb i (length (cfg_certificate_annotations certificate))) eqn:Hi; [reflexivity|].
   apply nth_error_None. apply Nat.ltb_ge in Hi. unfold cfg_finite_annotations; rewrite length_map; exact Hi.
 - intro i. exact (@invariant_array_of_lists_coverage cfg_annotation _ _ _ _ i H).
Qed.
Lemma cfg_finite_table_checks input certificate evidence project dimensions :
 finite_table_build (cfg_certificate_projection certificate)=Some project ->
 finite_table_build (cfg_certificate_dimensions certificate)=Some dimensions ->
 cfg_finite_indexed_check_with input certificate evidence (finite_table_value 0%nat project) (finite_table_lookup dimensions)=
 cfg_finite_indexed_check_with input certificate evidence (cfg_finite_projection certificate) (cfg_finite_dimensions certificate).
Proof.
 intros Hp Hd. unfold cfg_finite_indexed_check_with.
 apply cfg_input_indexed_bound_tables.
 - intro i; apply finite_table_value_spec; exact Hp.
 - intro i; apply finite_table_lookup_spec; exact Hd.
Qed.
Definition cfg_finite_indexed_check input certificate :=
 match cfg_finite_arrays certificate,
 finite_table_build (cfg_certificate_projection certificate),
 finite_table_build (cfg_certificate_dimensions certificate) with
 | Some arrays,Some project,Some dimensions=>
 cfg_finite_indexed_check_with input certificate (invariant_array_evidence arrays)
 (finite_table_value 0%nat project) (finite_table_lookup dimensions)
 | _,_,_=>false end.
Theorem cfg_finite_indexed_refines input certificate :
 cfg_finite_indexed_check input certificate=true -> cfg_finite_typed_check input certificate=true.
Proof.
 unfold cfg_finite_indexed_check.
 destruct (cfg_finite_arrays certificate) as [arrays|] eqn:Ha; [|discriminate].
 destruct (finite_table_build (cfg_certificate_projection certificate)) as [project|] eqn:Hp; [|discriminate].
 destruct (finite_table_build (cfg_certificate_dimensions certificate)) as [dimensions|] eqn:Hd; [|discriminate].
 rewrite (cfg_finite_table_checks _ _ _ _ _ Hp Hd).
 unfold cfg_finite_indexed_check_with,cfg_finite_typed_check.
 rewrite (cfg_input_indexed_bound_lookup _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
 (cfg_finite_arrays_lookup _ _ Ha)).
 apply cfg_input_indexed_bound_refines.
Qed.
Definition cfg_check_finite input certificate : option Q :=
 if cfg_finite_shape input certificate && cfg_finite_indexed_check input certificate
 then Some (flow_claimed (cfg_certificate_lp certificate)) else None.
Theorem cfg_finite_accepted_refines input certificate bound :
 cfg_check_finite input certificate=Some bound ->
 cfg_finite_shape input certificate=true /\ cfg_finite_typed_check input certificate=true /\
 bound=flow_claimed (cfg_certificate_lp certificate).
Proof.
 unfold cfg_check_finite. destruct (cfg_finite_shape input certificate && cfg_finite_indexed_check input certificate) eqn:H;
 [|discriminate]. intro Heq; inversion Heq; subst bound. apply andb_true_iff in H as [Hs Hi].
 split; [exact Hs|]. split; [apply cfg_finite_indexed_refines; exact Hi|reflexivity].
Qed.

From WcetProof Require Import CfgLocalTiming CfgServiceRealization CfgMaximalExecution LocalRoundTiming.
Definition cfg_finite_initial input file actualSigned actualUnsigned :=
 let region:=cfg_input_region input in
 (OrderState (LoopState (cfg_value_pc region) file (cfg_value_zero region)) actualSigned actualUnsigned,
 machine_round_initial (cfg_finite_model input) file (cfg_value_pc region)).
Theorem cfg_finite_maximal_bound input certificate bound file actualSigned actualUnsigned
 start departure labels events after finish :
 cfg_check_finite input certificate=Some bound ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers (cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed (cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (cfg_input_region input)) actualUnsigned ->
 local_pending_service (cfg_emitted_pending (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (cfg_finite_initial input file actualSigned actualUnsigned) start)
 departure (local_machine_delay (cfg_input_parameters input)) ->
 cfg_running_trace (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (cfg_finite_initial input file actualSigned actualUnsigned)
 start labels events after finish ->
 cfg_finite_maximal (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) after finish ->
 cfg_finished_at (order_code_image (cfg_input_code input)) (cfg_input_exit input) after /\ (finish-start<=bound)%Q.
Proof.
 intros Hcheck Hr Hs Hu Hservice Htrace Hmaximal.
 destruct (cfg_finite_accepted_refines _ _ _ Hcheck) as [_ [Htyped ->]].
 eapply cfg_input_checked_maximal_bound;
 [exact Htyped|exact Hr|exact Hs|exact Hu|exact Hservice|exact Htrace|exact Hmaximal].
Qed.
Theorem cfg_finite_no_infinite input certificate bound file actualSigned actualUnsigned states clocks labels events departure :
 cfg_check_finite input certificate=Some bound ->
 states 0%nat=cfg_finite_initial input file actualSigned actualUnsigned ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers (cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed (cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (cfg_input_region input)) actualUnsigned ->
 local_pending_service (cfg_emitted_pending (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (states 0%nat) (clocks 0%nat))
 departure (local_machine_delay (cfg_input_parameters input)) ->
 ~(forall n,cfg_running_update (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (states n) (clocks n) (labels n) (events n) (states (S n)) (clocks (S n))).
Proof.
 intros Hcheck Hstart Hr Hs Hu Hservice Hrun.
 destruct (cfg_finite_accepted_refines _ _ _ Hcheck) as [_ [Htyped _]].
 eapply cfg_input_checked_no_infinite;
 [exact Htyped|exact Hstart|exact Hr|exact Hs|exact Hu|exact Hservice|exact Hrun].
Qed.
