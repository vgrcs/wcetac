(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   UNTRUSTED evidence generation for the collecting numeric/local-memory profile.
   Search, graph construction, integer rounding and optimization witnesses below
   are conveniences, not assumptions of the consumer's acceptance theorem.
   The separate byte consumer checks the generated file against independent
   program/model inputs. No producer search is part of consumer execution.

   Exploration is a tree: every conservative cache outcome is retained. Dense
   ancestor counter rows can make evidence quadratic in the tree size. The
   explicit annotation budget limits exploration; exhaustion produces Unknown.
   Semantic integers/rationals use exact arbitrary precision throughout.
   Native indices are confined to this untrusted producer. *)
open Collecting_consumer

module B = Big_int_Z
exception Producer_unknown of string
exception Producer_invalid of string

let zero = B.zero_big_int
let one = B.unit_big_int
let nat = B.big_int_of_int
let q_integer number = { qnum = number; qden = one }
let q_zero = q_integer zero
let unknown message = raise (Producer_unknown message)
let invalid message = raise (Producer_invalid message)

let chars text =
  let result = ref [] in
  for index = String.length text - 1 downto 0 do
    result := text.[index] :: !result
  done;
  !result

let read_file path =
  let channel = open_in_bin path in
  Fun.protect ~finally:(fun () -> close_in_noerr channel) (fun () ->
    let buffer = Buffer.create 4096 in
    let chunk = Bytes.create 65536 in
    let rec loop () =
      let count = input channel chunk 0 (Bytes.length chunk) in
      if count = 0 then Buffer.contents buffer
      else (
        if B.gt_big_int (nat (Buffer.length buffer + count))
            collecting_default_limits.collecting_document_limit then
          unknown "independent input exceeds the default document budget";
        Buffer.add_subbytes buffer chunk 0 count; loop ())
    in
    loop ())

let tokens input =
  match wire_integers (wire_words input []) with
  | Some values -> values
  | None -> invalid "independent input contains an invalid integer"

let ceil_nonnegative value =
  if B.sign_big_int value.qden <= 0 || B.sign_big_int value.qnum < 0 then
    unknown "unsupported negative charge or invalid rational denominator";
  let quotient, remainder = B.quomod_big_int value.qnum value.qden in
  if B.eq_big_int remainder zero then quotient else B.succ_big_int quotient

type branch = { edge_id : int; destination : int; charge : B.big_int }
type node = {
  node_id : int;
  annotation : collecting_annotation;
  incoming : (int * int) option;
  mutable outgoing : branch list;
  mutable terminal : bool;
}
type generated_edge = { source : int; target : int; cost : B.big_int }

let explore input maximum =
  let program = input.collecting_input_program in
  let parameters = input.collecting_input_parameters in
  let bridge = local_machine_bridge_parameters parameters in
  let queue = Queue.create () in
  let reverse_nodes = ref [] in
  let reverse_edges = ref [] in
  let node_count = ref 0 in
  let edge_count = ref 0 in
  let allocate annotation incoming =
    if !node_count >= maximum then unknown "annotation budget exhausted";
    let node = { node_id = !node_count; annotation; incoming;
                 outgoing = []; terminal = false } in
    incr node_count;
    reverse_nodes := node :: !reverse_nodes;
    Queue.add node queue;
    node
  in
  ignore (allocate (collecting_initial_annotation program input.collecting_input_registers) None);
  while not (Queue.is_empty queue) do
    let node = Queue.take queue in
    let meaning = collecting_annotation_meaning node.annotation in
    node.terminal <- collecting_program_terminal program (fst meaning);
    match collecting_program_prepare program bridge parameters.local_machine_delay meaning with
    | RoundCoreUnknown _ -> unknown "a required abstract transfer is unsupported"
    | RoundCoreSuccess outputs ->
        if node.terminal && outputs <> [] then unknown "terminal annotation has successors";
        if not node.terminal && outputs = [] then unknown "nonterminal annotation has no successors";
        node.outgoing <- List.map (fun output ->
          let dimension = !edge_count in
          let next_annotation = collecting_annotation_reify program output.collecting_timed_after in
          let child = allocate next_annotation (Some (node.node_id, dimension)) in
          let charge = ceil_nonnegative
            (local_round_charge parameters.local_machine_delay output.collecting_timed_output_label) in
          reverse_edges := { source = node.node_id; target = child.node_id; cost = charge } :: !reverse_edges;
          incr edge_count;
          { edge_id = dimension; destination = child.node_id; charge }) outputs
  done;
  Array.of_list (List.rev !reverse_nodes), Array.of_list (List.rev !reverse_edges)

let certificate_of_tree nodes edges =
  let count = Array.length nodes in
  let dimensions = Array.length edges in
  if count = 0 || nodes.(0).terminal then unknown "nonempty producer received an empty execution tree";
  if count >= Sys.max_array_length then unknown "native producer array limit exhausted";
  if B.gt_big_int (B.mult_big_int (nat count) (nat dimensions))
      collecting_default_limits.collecting_obligation_limit then
    unknown "dense count rows exceed the default checking-work budget";
  let exit = count in
  let projected index = if nodes.(index).terminal then exit else index in
  let potentials = Array.make count zero in
  let chosen = Array.make count None in
  for index = count - 1 downto 0 do
    List.iter (fun branch ->
      if branch.destination <= index then unknown "producer tree order is inconsistent";
      let candidate = B.add_big_int branch.charge potentials.(branch.destination) in
      match chosen.(index) with
      | None -> potentials.(index) <- candidate; chosen.(index) <- Some branch
      | Some _ when B.gt_big_int candidate potentials.(index) ->
          potentials.(index) <- candidate; chosen.(index) <- Some branch
      | Some _ -> ()) nodes.(index).outgoing
  done;
  let primal = Array.make dimensions q_zero in
  let current = ref 0 in
  let path_length = ref 0 in
  while not nodes.(!current).terminal do
    if !path_length >= count then unknown "producer path construction failed to terminate";
    match chosen.(!current) with
    | None -> unknown "producer could not select a completed path"
    | Some branch ->
        primal.(branch.edge_id) <- q_integer one;
        current := branch.destination;
        incr path_length
  done;
  let rows = Array.make count [||] in
  Array.iter (fun node ->
    let row = match node.incoming with
      | None -> Array.make dimensions zero
      | Some (parent, dimension) ->
          let copied = Array.copy rows.(parent) in
          copied.(dimension) <- one;
          copied
    in
    rows.(node.node_id) <- row) nodes;
  let count_edges = Array.to_list (Array.mapi (fun dimension edge ->
    { count_source = nat edge.source; count_target = nat edge.target;
      count_dimension = Some (nat dimension) }) edges) in
  let flow_edges = Array.to_list (Array.map (fun edge ->
    { flow_source = nat (projected edge.source); flow_target = nat (projected edge.target);
      flow_capacity = one; flow_cost = edge.cost }) edges) in
  let lower = Array.to_list (Array.map (fun edge ->
    let slack = B.sub_big_int (B.sub_big_int potentials.(edge.source) potentials.(edge.target)) edge.cost in
    if B.sign_big_int slack < 0 then unknown "producer dual potential is inconsistent";
    q_integer slack) edges) in
  { collecting_finite_entry = nat 0;
    collecting_finite_annotations = Array.to_list (Array.map (fun node -> node.annotation) nodes);
    collecting_finite_coverage = Array.to_list (Array.map (fun node ->
      List.map (fun branch -> Some (nat branch.destination)) node.outgoing) nodes);
    collecting_finite_edges = Array.to_list (Array.map (fun node ->
      List.map (fun branch -> nat branch.edge_id) node.outgoing) nodes);
    collecting_finite_count_graph =
      { count_nodes = nat count; count_dimensions = nat dimensions;
        count_entries = [nat 0]; count_edges };
    collecting_finite_count_witness =
      { count_rows = Array.to_list (Array.map Array.to_list rows);
        count_upper = List.init dimensions (fun _ -> one) };
    collecting_finite_flow_graph =
      { flow_vertices = nat (count + 1); flow_entry = nat 0; flow_exit = nat exit; flow_edges };
    collecting_finite_flow_witness =
      { flow_columns = List.init dimensions nat;
        flow_primal = Array.to_list primal;
        flow_potential = Array.to_list (Array.map q_integer potentials) @ [q_zero];
        flow_lower = lower; flow_upper = List.init dimensions (fun _ -> q_zero);
        flow_claimed = q_integer potentials.(0) };
    collecting_finite_projection = List.init count (fun index -> nat (projected index)) }

let produce input maximum =
  match input.collecting_input_program.machine_program_code with
  | [] -> collecting_empty_certificate
  | _ -> let nodes, edges = explore input maximum in certificate_of_tree nodes edges

let self_check input certificate =
  if not (collecting_work_within collecting_default_limits certificate) then
    unknown "generated evidence exceeds the default checking-work budget";
  let check = match input.collecting_input_program.machine_program_code with
    | [] -> collecting_check_empty
    | _ -> collecting_check_indexed
  in
  match check input.collecting_input_program input.collecting_input_parameters
      input.collecting_input_registers certificate with
  | CollectingAccepted bound -> bound
  | CollectingInvalidEvidence -> unknown "generated evidence failed the independent typed checker"
  | CollectingUnknown -> unknown "the generated profile is unsupported by the checker"

let write_tokens_atomic path values =
  (* Establish the complete encoded size before creating any output file. *)
  ignore (List.fold_left (fun length value ->
    let next = B.add_big_int length (nat (String.length (B.string_of_big_int value) + 1)) in
    if B.gt_big_int next collecting_default_limits.collecting_document_limit then
      unknown "generated evidence exceeds the default document budget";
    next) one values);
  let temporary, channel = Filename.open_temp_file ~temp_dir:(Filename.dirname path)
    ".wcetac-collecting-" ".tmp" in
  let finished = ref false in
  Fun.protect ~finally:(fun () ->
    close_out_noerr channel;
    if not !finished then (try Sys.remove temporary with Sys_error _ -> ())) (fun () ->
      List.iter (fun value -> output_string channel (B.string_of_big_int value); output_char channel ' ') values;
      output_char channel '\n';
      close_out channel;
      Sys.rename temporary path;
      finished := true)

let () =
  try
    if Array.length Sys.argv <> 5 then
      unknown "usage: wcetac-collecting-producer PROGRAM MODEL CERTIFICATE MAX_ANNOTATIONS";
    let maximum = try int_of_string Sys.argv.(4)
      with Failure _ -> unknown "MAX_ANNOTATIONS must fit a positive native integer" in
    if maximum <= 0 || maximum >= Sys.max_array_length then
      unknown "MAX_ANNOTATIONS exceeds the producer array range";
    let program = chars (read_file Sys.argv.(1)) in
    let model = chars (read_file Sys.argv.(2)) in
    let independent = match collecting_decode_inputs program model with
      | NumericInputDecoded input -> input
      | NumericInputInvalid -> invalid "malformed independent program/model input"
      | NumericInputUnsupported -> unknown "unsupported independent program/model profile"
    in
    let certificate = produce independent maximum in
    let bound = self_check independent certificate in
    let packet = { collecting_packet_program_tokens = tokens program;
                   collecting_packet_model_tokens = tokens model;
                   collecting_packet_certificate = certificate } in
    let encoded = collecting_certificate_tokens packet in
    write_tokens_atomic Sys.argv.(3) encoded;
    Printf.printf "GENERATED untrusted collecting evidence: bound=%s/%s annotations=%d edges=%d\n"
      (B.string_of_big_int bound.qnum) (B.string_of_big_int bound.qden)
      (List.length certificate.collecting_finite_annotations)
      (List.length certificate.collecting_finite_count_graph.count_edges)
  with
  | Producer_invalid message -> Printf.eprintf "INVALID INPUT: %s\n" message; exit 1
  | Producer_unknown message -> Printf.eprintf "UNKNOWN: %s\n" message; exit 2
  | Sys_error message | Invalid_argument message | Failure message ->
      Printf.eprintf "UNKNOWN: %s\n" message; exit 2
  | Stack_overflow -> prerr_endline "UNKNOWN: producer stack exhausted"; exit 2
  | Out_of_memory -> prerr_endline "UNKNOWN: producer memory exhausted"; exit 2
