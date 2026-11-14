(* SPDX-License-Identifier: BSD-3-Clause
   Callback-free typed memory inputs and certificates. Certificate tables are
   converted to checked immutable arrays before semantic validation. *)
From Stdlib Require Import List Bool Arith ZArith QArith.
From WcetProof Require Import RegisterIdentity WordMemoryFinite AssemblyMemoryCFG
 CollectingFinite Invariant InvariantArray FiniteTable Flow LocalMachineProgram
 CfgFiniteCertificate MemoryPipelineClosure MemoryPipelineInput.
Import ListNotations.
Definition memory_finite_value := (cfg_finite_value * finite_word_memory)%type.
Definition memory_finite_value_meaning (a:memory_finite_value) : memory_cfg_annotation :=
 (cfg_finite_value_meaning (fst a),snd a).
Definition memory_finite_value_admitted (a:memory_finite_value) := cfg_finite_value_admitted (fst a).
Record memory_finite_input := MemoryFiniteInput {
 memory_input_code : list (Z*memory_cfg_instruction);
 memory_input_parameters : local_machine_parameters;
 memory_input_exit : Z;
 memory_input_region : memory_finite_value;
 memory_input_address_budget : nat
}.
Definition memory_finite_model input := local_machine_bridge_parameters (memory_input_parameters input).
Definition memory_finite_program input :=
 let region:=fst (memory_input_region input) in
 memory_input_program (memory_input_code input) (memory_input_exit input)
 (cfg_value_registers region) (cfg_value_pc region) (cfg_value_zero region)
 (cfg_value_signed region) (cfg_value_unsigned region) (snd (memory_input_region input)) (memory_input_address_budget input).
Record memory_finite_certificate := MemoryFiniteCertificate {
 memory_certificate_entry : nat;
 memory_certificate_annotations : list (memory_finite_value*collecting_finite_core);
 memory_certificate_coverage : list (list (option nat));
 memory_certificate_dimensions : list (list nat);
 memory_certificate_projection : list nat;
 memory_certificate_value_entry : nat;
 memory_certificate_value_rows : list memory_finite_value;
 memory_certificate_value_coverage : list (list (option nat));
 memory_certificate_sites : list Z;
 memory_certificate_terms : list (register_name*Z);
 memory_certificate_offsets : list (Z*Z);
 memory_certificate_upper : Z;
 memory_certificate_ranks : list (Z*Z);
 memory_certificate_rank_cap : Z;
 memory_certificate_flow : flow_graph;
 memory_certificate_lp : flow_witness
}.
Definition memory_finite_shape input certificate :=
 let size:=length (memory_certificate_annotations certificate) in
 let values:=length (memory_certificate_value_rows certificate) in
 Nat.eqb (length (memory_certificate_coverage certificate)) size &&
 Nat.eqb (length (memory_certificate_dimensions certificate)) size &&
 Nat.eqb (length (memory_certificate_projection certificate)) size &&
 Nat.ltb (memory_certificate_entry certificate) size &&
 Nat.eqb (length (memory_certificate_value_coverage certificate)) values &&
 Nat.ltb (memory_certificate_value_entry certificate) values &&
 forallb (fun a=>memory_finite_value_admitted (fst a)) (memory_certificate_annotations certificate) &&
 memory_finite_value_admitted (memory_input_region input) &&
 forallb memory_finite_value_admitted (memory_certificate_value_rows certificate) &&
 local_machine_parameters_admitted (memory_input_parameters input).
Definition memory_finite_arrays certificate :=
 invariant_array_of_lists (memory_certificate_entry certificate)
 (map (fun a=>(memory_finite_value_meaning (fst a),snd a)) (memory_certificate_annotations certificate))
 (memory_certificate_coverage certificate).
Definition memory_finite_value_arrays certificate :=
 invariant_array_of_lists (memory_certificate_value_entry certificate)
 (map memory_finite_value_meaning (memory_certificate_value_rows certificate))
 (memory_certificate_value_coverage certificate).
Definition memory_finite_check_with input certificate evidence values project dimensions :=
 let region:=fst (memory_input_region input) in
 memory_input_bound_check (memory_input_code input) (memory_finite_model input) (memory_input_exit input)
 (cfg_value_registers region) (cfg_value_pc region) (cfg_value_zero region)
 (cfg_value_signed region) (cfg_value_unsigned region) (snd (memory_input_region input)) (memory_input_address_budget input)
 evidence (local_machine_delay (memory_input_parameters input))
 (memory_certificate_flow certificate) (memory_certificate_lp certificate) project dimensions values
 (memory_certificate_sites certificate) (memory_certificate_terms certificate) (memory_certificate_offsets certificate)
 (memory_certificate_upper certificate) (memory_certificate_ranks certificate) (memory_certificate_rank_cap certificate).
Definition memory_check_finite input certificate : option Q :=
 if memory_finite_shape input certificate then
 match memory_finite_arrays certificate,memory_finite_value_arrays certificate,
 finite_table_build (memory_certificate_projection certificate),
 finite_table_build (memory_certificate_dimensions certificate) with
 |Some arrays,Some values,Some project,Some dimensions=>
 if memory_finite_check_with input certificate (invariant_array_evidence arrays) (invariant_array_evidence values)
 (finite_table_value 0%nat project) (finite_table_lookup dimensions)
 then Some (flow_claimed (memory_certificate_lp certificate)) else None
 |_,_,_,_=>None end else None.
Theorem memory_finite_accepted_refines input certificate bound :
 memory_check_finite input certificate=Some bound ->
 memory_finite_shape input certificate=true /\
 exists evidence values project dimensions,
 memory_finite_check_with input certificate evidence values project dimensions=true /\
 bound=flow_claimed (memory_certificate_lp certificate).
Proof.
 unfold memory_check_finite; destruct (memory_finite_shape input certificate) eqn:Hs; [|discriminate].
 destruct (memory_finite_arrays certificate) as [arrays|]; [|discriminate].
 destruct (memory_finite_value_arrays certificate) as [values|]; [|discriminate].
 destruct (finite_table_build (memory_certificate_projection certificate)) as [project|]; [|discriminate].
 destruct (finite_table_build (memory_certificate_dimensions certificate)) as [dimensions|]; [|discriminate].
 destruct (memory_finite_check_with _ _ _ _ _ _) eqn:Hcheck; [|discriminate].
 intro H; inversion H; subst; split; [reflexivity|]. do 4 eexists; split; [exact Hcheck|reflexivity].
Qed.

From WcetProof Require Import MachineInstructions MachineRoundCore AssemblyValueSemantics AssemblyOrderSemantics
 AssemblyOrderValues MemoryPipelineTiming MemoryPipelineService MemoryPipelineMaximal LocalRoundTiming.
Definition memory_finite_initial input file actualSigned actualUnsigned (memory:WordMemory.concrete_word_memory) :=
 let region:=fst (memory_input_region input) in
 ((OrderState (LoopState (cfg_value_pc region) file (cfg_value_zero region)) actualSigned actualUnsigned,memory),
 machine_round_initial (memory_finite_model input) file (cfg_value_pc region)).
Theorem memory_finite_maximal_bound input certificate bound file actualSigned actualUnsigned memory
 start departure labels events after finish :
 memory_check_finite input certificate=Some bound ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers (fst (memory_input_region input)))) file ->
 order_flag_gamma (cfg_value_signed (fst (memory_input_region input))) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (fst (memory_input_region input))) actualUnsigned ->
 finite_memory_gamma (snd (memory_input_region input)) memory ->
 local_pending_service (memory_emitted_pending (memory_finite_program input) (memory_finite_model input)
 (local_machine_delay (memory_input_parameters input)) (memory_finite_initial input file actualSigned actualUnsigned memory) start)
 departure (local_machine_delay (memory_input_parameters input)) ->
 memory_running_trace (memory_finite_program input) (memory_finite_model input)
 (local_machine_delay (memory_input_parameters input)) (memory_finite_initial input file actualSigned actualUnsigned memory)
 start labels events after finish ->
 memory_finite_maximal (memory_finite_program input) (memory_finite_model input)
 (local_machine_delay (memory_input_parameters input)) after finish ->
 memory_finished_at (memory_finite_program input) after /\ (finish-start<=bound)%Q.
Proof.
 intros Hcheck Hr Hs Hu Hm Hservice Htrace Hmaximal.
 destruct (memory_finite_accepted_refines _ _ _ Hcheck) as [_ [evidence [values [project [dimensions [Htyped ->]]]]]].
 unfold memory_finite_check_with in Htyped.
 eapply memory_input_checked_maximal_bound;
 [exact Htyped|exact Hr|exact Hs|exact Hu|exact Hm|exact Hservice|exact Htrace|exact Hmaximal].
Qed.
Theorem memory_finite_no_infinite input certificate bound file actualSigned actualUnsigned memory states clocks labels events :
 memory_check_finite input certificate=Some bound ->
 states 0%nat=memory_finite_initial input file actualSigned actualUnsigned memory ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers (fst (memory_input_region input)))) file ->
 order_flag_gamma (cfg_value_signed (fst (memory_input_region input))) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (fst (memory_input_region input))) actualUnsigned ->
 finite_memory_gamma (snd (memory_input_region input)) memory ->
 ~(forall n,memory_running_update (memory_finite_program input) (memory_finite_model input)
 (local_machine_delay (memory_input_parameters input)) (states n) (clocks n) (labels n) (events n) (states (S n)) (clocks (S n))).
Proof.
 intros Hcheck Hstart Hr Hs Hu Hm Hrun.
 destruct (memory_finite_accepted_refines _ _ _ Hcheck) as [_ [evidence [values [project [dimensions [Htyped _]]]]]].
 unfold memory_finite_check_with in Htyped.
 eapply memory_input_checked_no_infinite;
 [exact Htyped|exact Hstart|exact Hr|exact Hs|exact Hu|exact Hm|exact Hrun].
Qed.
