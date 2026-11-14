(* SPDX-License-Identifier: BSD-3-Clause
   Untrusted test-only graph and LP proposal generator. The extracted component
   checker recomputes successors and validates all bindings and exact witnesses.
   Longest-path search here is restricted to this fixture's acyclic annotation
   graph, not to acyclic source programs: its source has a backward branch. *)
open Cfg_closure
open Big_int_Z
let z = big_int_of_int
let q n = {qnum=z n; qden=z 1}
let lookup a i =
 if sign_big_int i < 0 || ge_big_int i (z (Array.length a)) then None
 else Some a.(int_of_big_int i)
let check problem evidence annotations coverage entry =
 let size = Array.length annotations in
 let sink = size in
 let project_index i = if cfg_local_terminal problem annotations.(i) then sink else i in
 let project n =
   if sign_big_int n < 0 || ge_big_int n (z size) then z sink
   else z (project_index (int_of_big_int n)) in
 let dims = Array.make size [] in
 let edges_rev = ref [] and edge_count = ref 0 in
 Array.iteri (fun source a ->
   let outputs = match cfg_local_timing_successors problem a with
     | Some xs -> xs | None -> failwith "unsupported timing row" in
   dims.(source) <- List.map2 (fun (_,label) target ->
     let target = match target with Some n -> int_of_big_int n | None -> failwith "missing target" in
     let index = !edge_count in incr edge_count;
     let cost = match label with LocalCacheMiss -> 2 | LocalCacheHit | LocalNoAccess -> 1 in
     edges_rev := {flow_source=z (project_index source); flow_target=z (project_index target);
       flow_capacity=z 89; flow_cost=z cost} :: !edges_rev;
     z index) outputs coverage.(source)) annotations;
 let edges = Array.of_list (List.rev !edges_rev) in
 let outgoing = Array.make (size+1) [] in
 Array.iteri (fun i e -> let source = int_of_big_int e.flow_source in
   outgoing.(source) <- i :: outgoing.(source)) edges;
 let colors = Array.make (size+1) 0 and distance = Array.make (size+1) 0 in
 let chosen = Array.make (size+1) None in
 let rec solve source =
   if colors.(source)=1 then failwith "test proposal requires an acyclic annotation graph";
   if colors.(source)=0 then begin
     colors.(source) <- 1;
     if source<>sink && outgoing.(source)=[] then failwith "nonterminal dead end";
     List.iter (fun i ->
       let e = edges.(i) in let target = int_of_big_int e.flow_target in
       solve target;
       let candidate = int_of_big_int e.flow_cost + distance.(target) in
       if candidate > distance.(source) then begin
         distance.(source) <- candidate; chosen.(source) <- Some i
       end) outgoing.(source);
     colors.(source) <- 2
   end in
 (* Solve every graph vertex, including isolated terminal annotation indices. *)
 for i=0 to size-1 do if project_index i<>sink then solve i done;
 let primal = Array.make !edge_count (q 0) in
 let rec mark source = if source<>sink then
   match chosen.(source) with None -> failwith "missing longest path"
   | Some i -> primal.(i)<-q 1; mark (int_of_big_int edges.(i).flow_target) in
 mark (project_index entry);
 let graph = {flow_vertices=z (size+1); flow_entry=z (project_index entry); flow_exit=z sink;
   flow_edges=Array.to_list edges} in
 let witness = {flow_columns=List.init !edge_count z; flow_primal=Array.to_list primal;
   flow_potential=Array.to_list (Array.map q distance);
   flow_lower=Array.to_list (Array.map (fun e -> q
     (distance.(int_of_big_int e.flow_source)-distance.(int_of_big_int e.flow_target)-int_of_big_int e.flow_cost)) edges);
   flow_upper=List.init !edge_count (fun _ -> q 0); flow_claimed=q distance.(project_index entry)} in
 let accept e g w d = cfg_input_up_bound_check e {qnum=z 3;qden=z 2} g w project (lookup d) in
 assert (accept evidence graph witness dims);
 let finite_value a = {cfg_value_pc=a.order_value_core.value_pc;
   cfg_value_registers=List.init 16 (fun i -> a.order_value_core.value_registers (z i));
   cfg_value_zero=a.order_value_core.value_zero; cfg_value_signed=a.order_value_signed;
   cfg_value_unsigned=a.order_value_unsigned} in
 let finite = cfg_make_up_finite_certificate (z entry)
   (Array.to_list (Array.map (fun (a,c) -> (finite_value a,c)) annotations))
   (Array.to_list coverage) (Array.to_list dims) (List.init size (fun i -> project (z i))) graph witness in
 assert (cfg_check_finite cfg_up_finite_input finite = Some witness.flow_claimed);
 let tokens = cfg_certificate_tokens finite in
 let serialized = String.concat " " (List.map string_of_big_int tokens) in
 let bytes s = List.init (String.length s) (String.get s) in
 assert (cfg_check_certificate_bytes cfg_up_finite_input (bytes serialized) = Some witness.flow_claimed);
 let encode ts = bytes (String.concat " " (List.map string_of_big_int ts)) in
 let program_bytes = encode (cfg_program_tokens cfg_up_finite_input.cfg_input_exit cfg_up_finite_input.cfg_input_code) in
 let model_bytes = encode (cfg_model_tokens cfg_up_finite_input.cfg_input_parameters cfg_up_finite_input.cfg_input_region) in
 assert (cfg_decode_inputs program_bytes model_bytes = NumericInputDecoded cfg_up_finite_input);
 assert (cfg_check_input_bytes program_bytes model_bytes (bytes serialized) = Some witness.flow_claimed);
 let packet = {cfg_packet_program=cfg_program_tokens cfg_up_finite_input.cfg_input_exit cfg_up_finite_input.cfg_input_code;
   cfg_packet_model=cfg_model_tokens cfg_up_finite_input.cfg_input_parameters cfg_up_finite_input.cfg_input_region;
   cfg_packet_certificate=finite} in
 let bound_bytes = encode (cfg_packet_tokens packet) in
 assert (cfg_check_bound_bytes program_bytes model_bytes bound_bytes = Some witness.flow_claimed);
 assert (cfg_check_budgeted_bytes collecting_default_limits program_bytes model_bytes bound_bytes = Some witness.flow_claimed);
 assert (cfg_check_budgeted_bytes {collecting_default_limits with collecting_document_limit=z 0}
   program_bytes model_bytes bound_bytes = None);
 let exact_limits = {collecting_default_limits with collecting_obligation_limit=cfg_structural_size finite} in
 assert (cfg_check_budgeted_bytes exact_limits program_bytes model_bytes bound_bytes = Some witness.flow_claimed);
 assert (cfg_check_budgeted_bytes {exact_limits with collecting_obligation_limit=sub_big_int exact_limits.collecting_obligation_limit (z 1)}
   program_bytes model_bytes bound_bytes = None);
 Printf.printf "Byte/structural budgets enforced; exact structural budget accepted.\n";
 assert (cfg_diagnostic_bytes collecting_default_limits program_bytes model_bytes bound_bytes = CfgAccepted witness.flow_claimed);
 assert (cfg_diagnostic_bytes {collecting_default_limits with collecting_document_limit=z 0}
   program_bytes model_bytes bound_bytes = CfgUnknown CfgDocumentLimit);
 assert (cfg_diagnostic_bytes {exact_limits with collecting_obligation_limit=sub_big_int exact_limits.collecting_obligation_limit (z 1)}
   program_bytes model_bytes bound_bytes = CfgUnknown CfgWorkLimit);
 assert (cfg_diagnostic_bytes collecting_default_limits program_bytes model_bytes (bytes "invalid") = CfgInvalidEvidence CfgEncoding);
 assert (cfg_diagnostic_bytes collecting_default_limits program_bytes model_bytes
   (encode (cfg_packet_tokens {packet with cfg_packet_program=[]})) = CfgInvalidEvidence CfgIdentity);
 assert (cfg_diagnostic_finite cfg_up_finite_input {finite with cfg_certificate_projection=[]} = CfgInvalidEvidence CfgShape);
 assert (cfg_diagnostic_finite cfg_up_finite_input {finite with cfg_certificate_lp={witness with flow_potential=[]}} = CfgInvalidEvidence CfgLP);
 assert (cfg_diagnostic_finite cfg_up_finite_input {finite with cfg_certificate_dimensions=
   List.map (List.map (fun _ -> z 999999)) finite.cfg_certificate_dimensions} = CfgInvalidEvidence CfgTiming);
 Printf.printf "Diagnostic consumer: accepted bound; encoding, identity, shape, timing, LP and resource-limit classifications checked.\n";

 assert (cfg_check_bound_bytes program_bytes model_bytes (bytes serialized) = None);
 assert (cfg_check_bound_bytes program_bytes model_bytes
   (encode (cfg_packet_tokens {packet with cfg_packet_program=[]})) = None);
 let other_model = {cfg_up_finite_input.cfg_input_parameters with local_machine_capacity=z 4} in
 assert (cfg_check_bound_bytes program_bytes
   (encode (cfg_model_tokens other_model cfg_up_finite_input.cfg_input_region)) bound_bytes = None);
 Printf.printf "Bound certificate accepted; program metadata mismatch, changed model and unbound certificate rejected.\n";
 let changed_program = encode (cfg_program_tokens cfg_up_finite_input.cfg_input_exit []) in
 assert (cfg_check_input_bytes changed_program model_bytes (bytes serialized) = None);
 Printf.printf "Independent program/model bytes decoded and checked; changed program rejected.\n";
 assert (cfg_check_certificate_bytes cfg_up_finite_input (bytes (serialized ^ " 42")) = None);
 assert (cfg_decode_certificate (bytes "57434343 3 1") = NumericInputUnsupported);
 assert (cfg_decode_certificate (bytes "57434343 3 2 nonsense") = NumericInputInvalid);
 Printf.printf "CFG certificate bytes roundtrip accepted: %d tokens; trailing data and incompatible profile rejected.\n" (List.length tokens);
 assert (cfg_check_finite cfg_up_finite_input {finite with cfg_certificate_dimensions=
   List.map (List.map (fun _ -> z 999999)) finite.cfg_certificate_dimensions} = None);
 let bad_columns = {witness with flow_columns=List.map (fun _ -> z 0) witness.flow_columns} in
 assert (cfg_check_finite cfg_up_finite_input {finite with cfg_certificate_lp=bad_columns} = None);
 let bad_potentials = {witness with flow_potential=[]} in
 assert (cfg_check_finite cfg_up_finite_input {finite with cfg_certificate_lp=bad_potentials} = None);
 assert (cfg_check_finite cfg_up_finite_input {finite with cfg_certificate_value_coverage=[]} = None);
 assert (cfg_check_finite cfg_up_finite_input {finite with cfg_certificate_value_entry=z 999} = None);
 assert (cfg_check_finite cfg_up_finite_input {finite with cfg_certificate_value_coverage=
   [[Some (z 1)];[Some (z 2);Some (z 3)];[Some (z 0)];[Some (z 4)];[]]} = None);
 assert (cfg_check_finite cfg_up_finite_input {finite with cfg_certificate_projection=[]} = None);
 assert (cfg_check_finite cfg_up_finite_input {finite with cfg_certificate_projection=
   List.map (fun _ -> z 0) finite.cfg_certificate_projection} = None);
 let bad_region = {cfg_up_finite_input.cfg_input_region with cfg_value_registers=[]} in
 assert (cfg_check_finite {cfg_up_finite_input with cfg_input_region=bad_region} finite = None);
 let bad_model = {cfg_up_finite_input.cfg_input_parameters with local_machine_delay=q (-1)} in
 assert (cfg_check_finite {cfg_up_finite_input with cfg_input_parameters=bad_model} finite = None);
 Printf.printf "Finite certificate accepted without callbacks; malformed projection, register region and delay rejected.\n";
 assert (not (cfg_input_up_check_with [] cfg_input_up_registers evidence {qnum=z 3;qden=z 2}
   graph witness project (lookup dims)));
 let different_registers = List.map (fun _ -> {interval_lower=z 1;interval_upper=z 1}) cfg_input_up_registers in
 assert (not (cfg_input_up_check_with cfg_input_up_code different_registers evidence {qnum=z 3;qden=z 2}
   graph witness project (lookup dims)));
 assert (not (accept evidence graph {witness with flow_claimed=q (distance.(project_index entry)-1)} dims));
 let too_small = {graph with flow_edges=List.map (fun e -> {e with flow_capacity=z 88}) graph.flow_edges} in
 assert (not (accept evidence too_small witness dims));
 let omitted = Array.copy dims in omitted.(entry)<-[];
 assert (not (accept evidence graph witness omitted));
 let missing = Array.copy coverage in missing.(entry)<-[];
 assert (not (accept {evidence with coverage_at=lookup missing} graph witness dims));
 Printf.printf "Combined increasing-loop components accepted: %d timing edges, exact LP claim %d.\n" !edge_count distance.(project_index entry);
 Printf.printf "Understated claim/capacities and omitted graph/invariant obligations rejected.\n";
 Printf.printf "Typed and byte input checks passed; default CLI migration remains pending.\n"
