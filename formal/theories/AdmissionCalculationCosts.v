(* SPDX-License-Identifier: BSD-3-Clause
   Admission-operation costs outside invariant validation. The price bounds a
   complete admission/conversion callback, including its nested domain tests;
   it is not a unit-cost assertion about interval or rational arithmetic.
   Shape, preparation and entry counters conservatively pay these callbacks. *)
From Stdlib Require Import List Arith Lia Bool.
From WcetProof Require Import CountCalculationWork CountQueryWork CountListWork
 InvariantShapeWork ValidationWork ArrayConstructionWork CfgFiniteCertificate
 MemoryPipelineFinite.
Local Open Scope nat_scope.
Definition admission_calculations {A} price (predicate:A->bool) rows :=
 count_calculation_list(fun row=>(((predicate row,1),0),price))rows.
Theorem admission_calculations_reference A price (predicate:A->bool) rows :
 fst(fst(admission_calculations price predicate rows))=admission_list_work predicate rows.
Proof.
 unfold admission_calculations,admission_list_work.
 rewrite count_calculation_list_reference,count_query_list_reference;reflexivity.
Qed.
Theorem admission_calculations_bound A price (predicate:A->bool) rows :
 snd(admission_calculations price predicate rows)<=price*snd(admission_list_work predicate rows).
Proof.
 pose proof(count_calculation_list_reached_bound A
 (fun row=>(((predicate row,1),0),price))price rows)as H.
 assert(Hlocal:forall row,snd(((predicate row,1),0),price)<=price*S(snd(fst(fst(((predicate row,1),0),price))))).
 { intro;cbn;lia. }
 specialize(H Hlocal);rewrite count_query_list_reference in H;exact H.
Qed.
Definition validation_admission_cost price w :=
 price*(validation_shape w+validation_preparation w+validation_entry_checks w).
Lemma validation_admission_cost_add price a b :
 validation_admission_cost price(validation_add a b)=
 validation_admission_cost price a+validation_admission_cost price b.
Proof. unfold validation_admission_cost,validation_add;cbn;nia. Qed.
Definition cfg_shape_calculations price (input:cfg_finite_input) c :=
 snd(admission_calculations price(fun a=>cfg_finite_value_admitted(fst a))(cfg_certificate_annotations c))+
 snd(admission_calculations price cfg_finite_value_admitted(cfg_certificate_value_rows c))+3*price.
Theorem cfg_shape_calculations_covered price input c :
 cfg_shape_calculations price input c<=price*snd(cfg_finite_shape_work input c).
Proof.
 unfold cfg_shape_calculations,cfg_finite_shape_work;cbn [snd].
 pose proof(admission_calculations_bound _ price(fun a=>cfg_finite_value_admitted(fst a))(cfg_certificate_annotations c)).
 pose proof(admission_calculations_bound _ price cfg_finite_value_admitted(cfg_certificate_value_rows c)).
 nia.
Qed.
Definition memory_shape_calculations price (input:memory_finite_input) c :=
 snd(admission_calculations price(fun a=>memory_finite_value_admitted(fst a))(memory_certificate_annotations c))+
 snd(admission_calculations price memory_finite_value_admitted(memory_certificate_value_rows c))+2*price.
Theorem memory_shape_calculations_covered price input c :
 memory_shape_calculations price input c<=price*snd(memory_finite_shape_work input c).
Proof.
 unfold memory_shape_calculations,memory_finite_shape_work;cbn [snd].
 pose proof(admission_calculations_bound _ price(fun a=>memory_finite_value_admitted(fst a))(memory_certificate_annotations c)).
 pose proof(admission_calculations_bound _ price memory_finite_value_admitted(memory_certificate_value_rows c)).
 nia.
Qed.
Print Assumptions admission_calculations_reference.
Print Assumptions cfg_shape_calculations_covered.
Print Assumptions memory_shape_calculations_covered.

From WcetProof Require Import ProgramSupportWork CfgInputAdmission MemoryPipelineInput
 ComparisonRound MemoryPipelineRound MachineInstructions RegisterIdentity.
Definition cfg_support_calculations price code :=
 snd(admission_calculations price(fun item=>
 comparison_round_fetch_supported(snd item)&&
 match occurrence_pc(Some(InstructionOccurrence 0(fst item)))with
 |PcOperand _=>true|_=>false end)code).
Definition memory_support_calculations price code :=
 snd(admission_calculations price(fun item=>
 memory_pipeline_supported(snd item)&&
 match occurrence_pc(Some(InstructionOccurrence 0(fst item)))with
 |PcOperand _=>true|_=>false end)code).
Theorem cfg_support_calculations_covered price code :
 cfg_support_calculations price code<=price*snd(cfg_code_supported_work code).
Proof. apply admission_calculations_bound. Qed.
Theorem memory_support_calculations_covered price code :
 memory_support_calculations price code<=price*snd(memory_code_supported_work code).
Proof. apply admission_calculations_bound. Qed.
(* At most three initial admission operations are reached after support
   succeeds; unsupported code skips them. The prepared consumer explicitly
   retains three entry units on both success and failure of those tests. *)
Definition initial_admission_allowance price (supported:bool) := if supported then 3*price else 0.
Lemma initial_admission_covered price supported :
 initial_admission_allowance price supported<=price*(if supported then 3 else 1).
Proof. destruct supported;cbn [initial_admission_allowance];lia. Qed.
(* The LR entry unit covers the parameter predicate together with the delay
   construction on success. Its price must bound that complete pair. *)
Lemma lr_admission_covered parameter_cost delay_cost price (valid:bool) :
 parameter_cost+ (if valid then delay_cost else 0)<=price ->
 parameter_cost+ (if valid then delay_cost else 0)<=price*1.
Proof. lia. Qed.
Print Assumptions cfg_support_calculations_covered.
Print Assumptions memory_support_calculations_covered.
