(* SPDX-License-Identifier: BSD-3-Clause
   Untrusted worklist producer; the extracted checker never calls this search.
   Accepted closure covers concrete successful prefixes; progress, termination
   and WCET are not certified here. *)
open Cfg_closure
open Big_int_Z
let nat = big_int_of_int
let lookup a n =
 if sign_big_int n < 0 || ge_big_int n (nat (Array.length a)) then None
 else Some a.(int_of_big_int n)
let run ?(inspect = fun _ _ _ _ -> ()) name expect_cycle problem seed =
 let rows = Hashtbl.create 128 and refs = Hashtbl.create 128 in
 let pending = Queue.create () in
 let size = ref 0 and obligations = ref 0 in
 let insert a =
   let found = ref None in
   for i = 0 to !size - 1 do
     if !found = None && cfg_annotation_included a (Hashtbl.find rows i)
     then found := Some i
   done;
   match !found with Some i -> i | None ->
     let i = !size in incr size; Hashtbl.add rows i a; Queue.add i pending; i
 in
 let entry = insert seed in
 while not (Queue.is_empty pending) do
   let i = Queue.take pending in
   match cfg_local_successors problem (Hashtbl.find rows i) with
   | None -> failwith (Printf.sprintf "unsupported transfer at annotation %d" i)
   | Some outputs ->
     obligations := !obligations + List.length outputs;
     let coverage = List.map (Option.map (fun a -> nat (insert a))) outputs in
     Hashtbl.add refs i coverage
 done;
 (* Freeze arrays before checking. No producer operation is accessible through
    either lookup callback; checking derives every successor again. *)
 let annotations = Array.init !size (Hashtbl.find rows) in
 let coverage = Array.init !size (Hashtbl.find refs) in
 let colors = Array.make !size 0 in
 let rec cycle i =
   if colors.(i) = 1 then true else if colors.(i) = 2 then false else begin
     colors.(i) <- 1;
     let found = List.exists (function None -> false | Some n -> cycle (int_of_big_int n)) coverage.(i) in
     colors.(i) <- 2; found
   end in
 let cyclic = cycle entry in
 if expect_cycle then assert cyclic;
 let evidence = { annotation_count = nat !size; entry_reference = nat entry;
   annotation_at = lookup annotations; coverage_at = lookup coverage } in
 let work = cfg_local_check_work problem evidence in
 assert work.invariant_check_result;
 assert (eq_big_int work.invariant_annotation_visits (nat !size));
 assert (eq_big_int work.invariant_coverage_visits (nat !obligations));
 let missing = Array.copy coverage in missing.(entry) <- [];
 assert (not (cfg_local_check problem { evidence with coverage_at = lookup missing }));
 let badref = Array.copy coverage in
 badref.(entry) <- List.map (fun _ -> Some (nat !size)) badref.(entry);
 assert (not (cfg_local_check problem { evidence with coverage_at = lookup badref }));
 Printf.printf "%s: stabilized, %d annotations, %d local obligations.\n" name !size !obligations;
 Printf.printf "Independent local closure: passed; omitted successors and invalid references: rejected.\n";
 Printf.printf "No traversal bound or iteration budget supplied. Concrete prefix coverage proved; progress, termination and timing not certified.\n";
 inspect evidence annotations coverage entry

let () =
 assert (not cfg_empty_components);
 assert (cfg_flow_capacities_ok cfg_capacity_graph (nat 5) (nat 2));
 let under_capacity = { cfg_capacity_graph with flow_edges =
   List.map (fun e -> { e with flow_capacity = nat 88 }) cfg_capacity_graph.flow_edges } in
 assert (not (cfg_flow_capacities_ok under_capacity (nat 5) (nat 2)));
 Printf.printf "Derived flow capacity: 89 accepted; 88 rejected.\n";
 assert (eq_big_int (cfg_total_round_capacity (nat 5) (nat 2)) (nat 89));
 assert (cfg_flow_row_ok cfg_demo cfg_flow_fixture cfg_flow_fixture_delay
   cfg_flow_fixture_graph (fun n -> n) cfg_flow_fixture_dims zero_big_int);
 let cheap = { cfg_flow_fixture_graph with flow_edges =
   List.map (fun e -> { e with flow_cost = nat 1 }) cfg_flow_fixture_graph.flow_edges } in
 assert (not (cfg_flow_row_ok cfg_demo cfg_flow_fixture cfg_flow_fixture_delay
   cheap (fun n -> n) cfg_flow_fixture_dims zero_big_int));
 assert (not (cfg_flow_row_ok cfg_demo cfg_flow_fixture cfg_flow_fixture_delay
   cfg_flow_fixture_graph (fun n -> n) (fun _ -> Some [nat 1; nat 0]) zero_big_int));
 Printf.printf "Flow binding: fractional charge covered; understated charge and swapped edges rejected.\n";
 (match cfg_local_timing_successors cfg_demo cfg_demo.cfg_local_entry with
 | Some outputs -> assert (List.map snd outputs = [LocalCacheHit; LocalCacheMiss])
 | None -> failwith "missing timing successors");
 Printf.printf "Uncertain fetch: hit and miss labels retained.\n";
 let false_terminal = { cfg_demo with cfg_local_exit = zero_big_int } in
 let omitted = { annotation_count = nat 1; entry_reference = zero_big_int;
   annotation_at = lookup [|cfg_demo.cfg_local_entry|];
   coverage_at = lookup [|[]|] } in
 assert (not (cfg_local_check false_terminal omitted));
 Printf.printf "Present instruction at declared exit: omitted successors rejected.\n";
 run "Countdown [1,3]" false cfg_demo cfg_demo.cfg_local_entry;
 let a, c = cfg_demo.cfg_local_entry in
 let registers key = if eq_big_int key zero_big_int
   then { interval_lower = nat 1; interval_upper = nat 4 }
   else a.order_value_core.value_registers key in
 let wider = { a with order_value_core = { a.order_value_core with value_registers = registers } } in
 let wider_core = { c with collecting_finite_registers_state =
   List.mapi (fun i x -> if i = 0 then registers zero_big_int else x) c.collecting_finite_registers_state } in
 run "Nonleast entry [1,4] covering [1,3]" false cfg_demo (wider,wider_core);
 run "Stationary positive loop" true cfg_stationary_demo cfg_stationary_demo.cfg_local_entry

let () = run ~inspect:(Cfg_bound_proposal.check cfg_input_up_problem) "Increasing loop combined evidence" false cfg_input_up_problem cfg_input_up_problem.cfg_local_entry

let () = run "Unconditional self-loop" true cfg_unconditional_demo cfg_unconditional_demo.cfg_local_entry
