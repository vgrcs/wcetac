(* SPDX-License-Identifier: BSD-3-Clause *)
open Memory_value_tests
(* This bounded traversal is test-only evidence generation. The extracted
   checker checks the resulting immutable annotations without running it. *)
let cold_certificate () =
 let entries=Hashtbl.create 64 in
 let next=ref 0 in
 let rec visit depth annotation =
   assert(depth<32 && !next<4096);
   let index= !next in incr next;
   let outputs=match memory_local_successors memory_pipeline_cold_problem annotation with
     |Some outputs->outputs |None->failwith "unsupported cold memory transfer" in
   let coverage=List.map (function None->None |Some a->Some(Big_int_Z.big_int_of_int(visit (depth+1) a))) outputs in
   Hashtbl.add entries index (annotation,coverage);
   index in
 let entry=visit 0 memory_pipeline_cold_initial in
 let at project i =
   try Some(project(Hashtbl.find entries (Big_int_Z.int_of_big_int i))) with Not_found->None in
 ({annotation_count=Big_int_Z.big_int_of_int !next;
   entry_reference=Big_int_Z.big_int_of_int entry;
   annotation_at=at fst;coverage_at=at snd},!next)
let loop_certificate () =
 let annotations=Hashtbl.create 64 and refs=Hashtbl.create 64 in
 let next=ref 0 in
 let rec visit annotation =
   let found=Hashtbl.fold (fun index previous found->match found with
     |Some _->found |None->if memory_annotation_included annotation previous then Some index else None) annotations None in
   match found with Some index->index |None->
   assert(!next<4096);
   let index= !next in incr next;
   Hashtbl.add annotations index annotation;
   let outputs=match memory_local_successors memory_pipeline_loop_problem annotation with
     |Some outputs->outputs |None->failwith "unsupported backward memory edge" in
   Hashtbl.add refs index (List.map(function None->None |Some a->Some(Big_int_Z.big_int_of_int(visit a))) outputs);
   index in
 let entry=visit memory_pipeline_cold_initial in
 let at table i =try Some(Hashtbl.find table (Big_int_Z.int_of_big_int i)) with Not_found->None in
 ({annotation_count=Big_int_Z.big_int_of_int !next;entry_reference=Big_int_Z.big_int_of_int entry;
 annotation_at=at annotations;coverage_at=at refs},!next)
let () =
 let loop,loop_states=loop_certificate() in
 assert(memory_local_check memory_pipeline_loop_problem loop);
 Printf.printf "Backward store/branch CFG invariant accepted (%d explicit annotations); no traversal bound used.\n" loop_states;
 let evidence,visited=cold_certificate() in
 assert(memory_local_check memory_pipeline_cold_problem evidence);
 let omitted={evidence with coverage_at=(fun i->if Big_int_Z.eq_big_int i evidence.entry_reference then Some [] else evidence.coverage_at i)} in
 assert(not(memory_local_check memory_pipeline_cold_problem omitted));
 Printf.printf "Cold-entry load/store CFG coverage accepted (%d explicit annotations); omitted fetch successors rejected.\n" visited;
 assert(memory_local_check memory_pipeline_test_problem memory_pipeline_test_evidence);
 assert(not(memory_local_check memory_pipeline_test_problem memory_pipeline_missing_load));
 let ops=memory_cfg_ops memory_cfg_test_problem in
 assert(check_invariant ops () memory_cfg_test_evidence);
 assert(check_invariant ops () memory_cfg_nonleast);
 assert(not(check_invariant ops () memory_cfg_omitted));
 (match memory_round_test_first with
 |RoundCoreSuccess ((_,memory),prepared)->
   assert(Big_int_Z.eq_big_int (memory Big_int_Z.zero_big_int) (Big_int_Z.big_int_of_int 5));
   (match prepared.machine_round_prepared_after.round_core_slots.round_core_slot1 with
   |RoundActive task->assert(task.round_core_task_phase=RoundMEM)
   |_->assert false)
 |_->assert false);
 (match memory_round_test_second with
 |RoundCoreSuccess ((state,_),_)->
   assert(Big_int_Z.eq_big_int (register_read state.order_core.loop_registers R2) (Big_int_Z.big_int_of_int 5));
   assert(Big_int_Z.eq_big_int (order_pc state) (Big_int_Z.big_int_of_int 8))
 |_->assert false);
 (match memory_collecting_first with
 |RoundCoreSuccess [((_,memory),prepared)]->
   assert(memory=[InitializedWord { interval_lower=Big_int_Z.big_int_of_int 5; interval_upper=Big_int_Z.big_int_of_int 5 }]);
   (match prepared.collecting_prepared_after.collecting_core_slots.collecting_slot1 with
   |CollectingActive task->assert(task.collecting_task_phase=RoundMEM)
   |_->assert false)
 |_->assert false);
 (match memory_collecting_second with
 |RoundCoreSuccess [((state,_),prepared)]->
   let expected={interval_lower=Big_int_Z.big_int_of_int 5;interval_upper=Big_int_Z.big_int_of_int 5} in
   assert(register_read state.order_value_core.value_registers R2=expected);
   assert(register_read prepared.collecting_prepared_after.collecting_registers R2=expected)
 |_->assert false);
 (match amemory_issue memory_cfg_test_problem memory_round_test_model memory_collecting_fetch with
 |RoundCoreSuccess outputs->assert(List.map (fun issue->issue.collecting_issue_hit) outputs=[true;false])
 |_->assert false);
 print_endline "Memory value invariants and concrete/collecting overlapping store/load rounds passed; no WCET admission claimed."

let () =
 let z=Big_int_Z.big_int_of_int in
 let check evidence offsets upper = memory_potential_check memory_cfg_test_problem
   evidence [z 0;z 4] [] offsets (z upper) in
 assert(check memory_cfg_test_evidence memory_test_offsets 2);
 assert(not(check memory_cfg_test_evidence memory_test_offsets 1));
 assert(not(check memory_cfg_omitted memory_test_offsets 2));
 assert(not(check memory_cfg_test_evidence [z 0,z 2;z 4,z 2;z 8,z 0] 2));
 print_endline "Memory potential checker accepted bound 2; understated, omitted and unpaid evidence rejected."

let () =
 let z=Big_int_Z.big_int_of_int in
 assert(memory_potential_check memory_wide_problem memory_wide_evidence
   [z 0;z 4] [R1,z 1] memory_test_offsets (z 12));
 print_endline "Memory affine bound preserves uncertain untouched registers across store/load."

let () =
 let z=Big_int_Z.big_int_of_int in
 assert(memory_total_check memory_cfg_test_problem memory_cfg_test_evidence
   [z 0] [] [z 0,z 1;z 4,z 0;z 8,z 0] (z 1) [z 4,z 1] (z 1));
 assert(memory_potential_check memory_count_self_problem memory_self_evidence [] [] [] (z 0));
 assert(not(memory_total_check memory_count_self_problem memory_self_evidence [] [] [] (z 0) [] (z 0)));
 print_endline "Memory progress checker accepts paid/unpaid steps and rejects an uncounted infinite self-loop."


let () =
 let z=Big_int_Z.big_int_of_int in
 let check problem = memory_bound_components_check problem memory_pipeline_test_evidence
   memory_bound_delay memory_bound_graph memory_bound_witness (fun n -> n) memory_bound_dims
   memory_cfg_test_evidence [z 0;z 4] [] memory_test_offsets (z 2) [] (z 0) in
 assert(check memory_pipeline_test_problem);
 assert(not(check memory_inconsistent_exit_problem));
 print_endline "Memory timing/count/exact-LP components accepted; mismatched exits rejected (live-entry fixture, not byte-profile admission)."


let () =
 let z=Big_int_Z.big_int_of_int in
 assert(memory_code_supported memory_input_test_code);
 assert(not(memory_input_bound_check memory_input_test_code memory_round_test_model (z 8)
   memory_input_test_registers (z 0) false None None [UninitializedWord] (z 8)
   memory_pipeline_test_evidence memory_bound_delay memory_bound_graph memory_bound_witness
   (fun n -> n) memory_bound_dims memory_cfg_test_evidence [z 0;z 4] [] memory_test_offsets (z 2) [] (z 0)));
 print_endline "Independent cold-input admission rejects the live-entry memory certificate."


let () =
 let z=Big_int_Z.big_int_of_int in
 let evidence,_=cold_certificate() in
 let project i=match evidence.coverage_at i with Some []->z 1 |_->z 0 in
 let dims i=Option.map (List.map(function
   |Some target->project target |None->failwith "unexpected infeasible fixture edge")) (evidence.coverage_at i) in
 assert(memory_input_bound_check memory_input_test_code memory_round_test_model (z 8)
   memory_input_test_registers (z 0) false None None [UninitializedWord] (z 8)
   evidence memory_bound_delay memory_cold_test_graph memory_cold_test_witness project dims
   memory_cfg_test_evidence [z 0;z 4] [] memory_test_offsets (z 2) [] (z 0));
 print_endline "Independent cold-input store/load timing/count/LP evidence accepted (coarse bound 15)."


let () =
 let z=Big_int_Z.big_int_of_int in
 let evidence,n=cold_certificate() in
 let get = function Some x->x |None->failwith "missing fixture annotation" in
 let value (v,cells) =
   ({cfg_value_pc=v.order_value_core.value_pc;
     cfg_value_registers=List.init 16 (fun i->v.order_value_core.value_registers (z i));
     cfg_value_zero=v.order_value_core.value_zero;
     cfg_value_signed=v.order_value_signed;cfg_value_unsigned=v.order_value_unsigned},cells) in
 let project i=match evidence.coverage_at i with Some []->z 1 |_->z 0 in
 let certificate={memory_finite_empty_certificate with
   memory_certificate_annotations=List.init n (fun i->let a,c=get(evidence.annotation_at(z i)) in value a,c);
   memory_certificate_coverage=List.init n (fun i->get(evidence.coverage_at(z i)));
   memory_certificate_dimensions=List.init n (fun i->List.map(fun target->project(get target))(get(evidence.coverage_at(z i))));
   memory_certificate_projection=List.init n (fun i->project(z i));
   memory_certificate_value_rows=List.init 3 (fun i->value(get(memory_cfg_test_evidence.annotation_at(z i))));
   memory_certificate_value_coverage=List.init 3 (fun i->get(memory_cfg_test_evidence.coverage_at(z i)))} in
 assert(memory_check_finite memory_finite_cold_input certificate=Some memory_cold_test_witness.flow_claimed);
 assert(memory_diagnostic_finite memory_finite_cold_input certificate=MemoryAccepted memory_cold_test_witness.flow_claimed);
 assert(memory_diagnostic_finite memory_finite_cold_input {certificate with memory_certificate_dimensions=[]}=MemoryInvalidEvidence CfgShape);
 assert(memory_diagnostic_finite memory_finite_cold_input {certificate with memory_certificate_upper=z 0}=MemoryInvalidEvidence CfgPotential);
 assert(memory_diagnostic_finite {memory_finite_cold_input with memory_input_address_budget=z 0} certificate=MemoryUnknown CfgInvariant);
 assert(memory_check_finite memory_finite_cold_input {certificate with memory_certificate_dimensions=[]}=None);
 assert(memory_check_finite memory_finite_cold_input {certificate with memory_certificate_entry=z n}=None);
 assert(memory_check_finite memory_finite_cold_input memory_finite_empty_certificate=None);
 let bytes tokens=let s=String.concat " " (List.map Big_int_Z.string_of_big_int tokens) in List.init (String.length s) (String.get s) in
 let input=memory_finite_cold_input in
 let program=bytes(memory_program_tokens input.memory_input_exit input.memory_input_code) in
 let model=bytes(memory_model_tokens input.memory_input_parameters input.memory_input_region input.memory_input_address_budget) in
 let tokens=memory_certificate_tokens certificate in
 assert(memory_check_input_bytes program model (bytes tokens)=Some memory_cold_test_witness.flow_claimed);
 assert(memory_check_input_bytes program model (bytes(tokens@[z 0]))=None);
 (match tokens with magic::version::_profile::body->
 assert(memory_check_input_bytes program model (bytes(magic::version::z 2::body))=None) |_->assert false);
 assert(memory_check_input_bytes (program@[' ';'0']) model (bytes tokens)=None);
 let packet={memory_packet_program=memory_program_tokens input.memory_input_exit input.memory_input_code;
   memory_packet_model=memory_model_tokens input.memory_input_parameters input.memory_input_region input.memory_input_address_budget;
   memory_packet_certificate=certificate} in
 let packet_bytes=bytes(memory_packet_tokens packet) in
 assert(memory_diagnostic_bytes collecting_default_limits program model packet_bytes=MemoryAccepted memory_cold_test_witness.flow_claimed);
 assert(memory_diagnostic_bytes {collecting_default_limits with collecting_document_limit=z 0} program model packet_bytes=MemoryUnknown CfgDocumentLimit);
 assert(memory_diagnostic_bytes {collecting_default_limits with collecting_obligation_limit=z 0} program model packet_bytes=MemoryUnknown CfgWorkLimit);
 assert(memory_diagnostic_bytes collecting_default_limits program model (packet_bytes@[' ';'0'])=MemoryInvalidEvidence CfgEncoding);
 (match Sys.getenv_opt "WCETAC_MEMORY_FIXTURE_DIR" with None->() |Some dir->
 let write name data=let ch=open_out_bin(Filename.concat dir name) in
 Fun.protect ~finally:(fun()->close_out_noerr ch) (fun()->List.iter(output_char ch)data) in
 write "program.tokens" program; write "model.tokens" model; write "certificate.tokens" packet_bytes;
 write "wrong-model.tokens" (bytes(memory_packet_tokens {packet with memory_packet_model=[]}));
 write "unbound.tokens" (bytes tokens));
 assert(memory_check_bound_bytes program model packet_bytes=Some memory_cold_test_witness.flow_claimed);
 assert(memory_check_bound_bytes program model (bytes tokens)=None);
 assert(memory_check_bound_bytes program model (packet_bytes@[' ';'0'])=None);
 assert(memory_check_bound_bytes program model (bytes(memory_packet_tokens {packet with memory_packet_program=[]}))=None);
 assert(memory_check_bound_bytes program model (bytes(memory_packet_tokens {packet with memory_packet_model=[]}))=None);
 print_endline "Bound memory packets accept matching inputs and reject source/model mismatches and unbound evidence.";
 print_endline "Finite memory certificate and three-file decoding accepted at bound 15; malformed tables, trailing data and old profiles rejected."
