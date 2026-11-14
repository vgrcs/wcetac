(* SPDX-License-Identifier: BSD-3-Clause
   Untrusted CFG producer: value fixpoint, independent potential/progress search,
   collecting pipeline fixpoint, GLPK witness, and certificate serialization. *)
open Cfg_producer_kernel
open Big_int_Z
let z = big_int_of_int
let unknown s = failwith s
let read p = let c=open_in_bin p in Fun.protect ~finally:(fun ()->close_in_noerr c)
 (fun ()->really_input_string c (in_channel_length c))
let chars s = List.init (String.length s) (String.get s)
let finite_value a = {cfg_value_pc=a.order_value_core.value_pc;
 cfg_value_registers=List.init 16 (fun i->a.order_value_core.value_registers (z i));
 cfg_value_zero=a.order_value_core.value_zero;cfg_value_signed=a.order_value_signed;cfg_value_unsigned=a.order_value_unsigned}
let find_cover included rows output =
 let rec go i=function []->unknown "missing coverage" | a::rest->if included output a then z i else go (i+1) rest in go 0 rows
let write path text = let c=open_out_bin path in Fun.protect ~finally:(fun ()->close_out_noerr c) (fun ()->output_string c text)
let solve_glpk bridge graph =
 let input=Filename.temp_file "wcetac-glpk-" ".graph" and output=Filename.temp_file "wcetac-glpk-" ".witness" in
 Fun.protect ~finally:(fun ()->List.iter (fun p->try Sys.remove p with Sys_error _->()) [input;output]) (fun ()->
 let ints=[graph.flow_vertices;graph.flow_entry;graph.flow_exit;z (List.length graph.flow_edges)] @
 List.concat_map (fun e->[e.flow_source;e.flow_target;e.flow_capacity;e.flow_cost]) graph.flow_edges in
 write input (String.concat " " (List.map string_of_big_int ints));
 let pid=Unix.create_process "python3" [|"python3";bridge;input;output|] Unix.stdin Unix.stdout Unix.stderr in
 (match snd (Unix.waitpid [] pid) with Unix.WEXITED 0->()|_->unknown "GLPK proposal failed");
 let tokens=String.split_on_char ' ' (String.trim (read output)) |> List.filter ((<>) "") |> List.map big_int_of_string in
 let rest=ref tokens in let rational ()=match !rest with n::d::xs when sign_big_int d>0->rest:=xs;{qnum=n;qden=d}|_->unknown "malformed GLPK witness" in
 let take n=List.init n (fun _->rational ()) in
 let m=List.length graph.flow_edges in
 let x=take m in let p=take (int_of_big_int graph.flow_vertices) in let l=take m in let u=take m in let claim=rational () in
 if !rest<>[] then unknown "trailing GLPK witness";
 {flow_columns=List.init m z;flow_primal=x;flow_potential=p;flow_lower=l;flow_upper=u;flow_claimed=claim})
let produce input sites bridge =
 let problem=cfg_finite_problem input in
 let initial=cfg_finite_value_meaning input.cfg_input_region in
 let program=order_code_image input.cfg_input_code in
 let rows=match Cfg_order_search.values (order_program_thresholds input.cfg_input_code) program input.cfg_input_exit initial with
 |Some rows->rows|None->unknown "value invariant search failed" in
 let w=match Cfg_order_search.potential program input.cfg_input_exit initial rows sites (z 256) with
 |Some w->w|None->unknown "no affine count potential in candidate family" in
 let ranks,rank_cap=match Cfg_order_search.progress program input.cfg_input_exit rows sites with
 |Some x->x|None->unknown "no checked control progress" in
 let value_coverage=List.map (fun a->match program a.order_value_core.value_pc with
 |None when eq_big_int a.order_value_core.value_pc input.cfg_input_exit->[]
 |_->match order_successors program a with None->unknown "unsupported value successor"|Some outputs->
 List.map (fun b->Some(find_cover order_included rows b)) outputs) rows in
 (* No count bound is passed to this fixed-point calculation. *)
 let annotations=Hashtbl.create 128 and refs=Hashtbl.create 128 and pending=Queue.create () in
 let size=ref 0 in
 let insert a =
 let found=ref None in for i=0 to !size-1 do
 if !found=None && cfg_annotation_included a (Hashtbl.find annotations i) then found:=Some i done;
 match !found with Some i->i|None->let i= !size in incr size;Hashtbl.add annotations i a;Queue.add i pending;i in
 let entry=insert problem.cfg_local_entry in
 while not(Queue.is_empty pending) do
 let i=Queue.take pending in
 match cfg_local_successors problem (Hashtbl.find annotations i) with
 |None->unknown "unsupported pipeline transfer"
 |Some outputs->Hashtbl.add refs i (List.map (Option.map (fun a->z(insert a))) outputs)
 done;
 let annotations=Array.init !size (Hashtbl.find annotations) and coverage=Array.init !size (Hashtbl.find refs) in
 let sink= !size in let project i=if cfg_local_terminal problem annotations.(i) then sink else i in
 let capacity=cfg_total_round_capacity w.affine_witness_upper rank_cap in
 let delay=input.cfg_input_parameters.local_machine_delay in
 let miss=max_big_int unit_big_int (div_big_int (add_big_int delay.qnum (pred_big_int delay.qden)) delay.qden) in
 let edges=ref [] and edge_id=ref 0 in
 let dimensions=Array.mapi (fun i a->match cfg_local_timing_successors problem a with
 |None->unknown "unsupported timing transfer"
 |Some outputs->List.map2 (fun (_,label) target->
 let target=match target with Some n->int_of_big_int n|None->unknown "missing timing coverage" in
 let edge= !edge_id in incr edge_id;
 edges:={flow_source=z(project i);flow_target=z(project target);flow_capacity=capacity;
 flow_cost=(match label with LocalCacheMiss->miss|_->unit_big_int)}::!edges;z edge) outputs coverage.(i)) annotations in
 let graph={flow_vertices=z(sink+1);flow_entry=z(project entry);flow_exit=z sink;flow_edges=List.rev !edges} in
 let lp=solve_glpk bridge graph in
 let certificate={cfg_certificate_entry=z entry;
 cfg_certificate_annotations=Array.to_list(Array.map(fun(a,c)->finite_value a,c) annotations);
 cfg_certificate_coverage=Array.to_list coverage;cfg_certificate_dimensions=Array.to_list dimensions;
 cfg_certificate_projection=List.init !size (fun i->z(project i));
 cfg_certificate_value_initial=input.cfg_input_region;cfg_certificate_value_rows=List.map finite_value rows;
 cfg_certificate_value_entry=find_cover order_included rows initial;cfg_certificate_value_coverage=value_coverage;
 cfg_certificate_sites=sites;cfg_certificate_terms=w.affine_witness_terms;cfg_certificate_offsets=w.affine_witness_offsets;
 cfg_certificate_upper=w.affine_witness_upper;cfg_certificate_ranks=ranks;cfg_certificate_rank_cap=rank_cap;
 cfg_certificate_flow=graph;cfg_certificate_lp=lp} in
 (match cfg_diagnostic_finite input certificate with CfgAccepted _->()|_->unknown "generated evidence failed exact validation");
 Printf.eprintf "GLPK evidence: annotations=%d edges=%d count=%s bound=%s/%s\n" !size !edge_id
 (string_of_big_int w.affine_witness_upper) (string_of_big_int lp.flow_claimed.qnum) (string_of_big_int lp.flow_claimed.qden);
 certificate
let () = try
 if Array.length Sys.argv<>6 then unknown "usage: cfg-producer PROGRAM MODEL COUNT_PCS CERTIFICATE GLPK_BRIDGE";
 let input=match cfg_decode_inputs (chars(read Sys.argv.(1))) (chars(read Sys.argv.(2))) with
 |NumericInputDecoded i->i|_->unknown "unsupported or invalid independent inputs" in
 let sites=String.split_on_char ',' Sys.argv.(3) |> List.map big_int_of_string in
 let certificate=produce input sites Sys.argv.(5) in
 let packet={cfg_packet_program=cfg_program_tokens input.cfg_input_exit input.cfg_input_code;
 cfg_packet_model=cfg_model_tokens input.cfg_input_parameters input.cfg_input_region;cfg_packet_certificate=certificate} in
 let text=String.concat " " (List.map string_of_big_int (cfg_packet_tokens packet))^"\n" in
 let target=Sys.argv.(4) in let tmp=Filename.temp_file ~temp_dir:(Filename.dirname target) ".wcetac-cert-" ".tmp" in
 Fun.protect ~finally:(fun ()->try Sys.remove tmp with Sys_error _->()) (fun ()->write tmp text;Sys.rename tmp target)
 with Failure s|Sys_error s|Invalid_argument s->Printf.eprintf "UNKNOWN: %s\n" s;exit 2
 |Stack_overflow|Out_of_memory->prerr_endline "UNKNOWN: producer resources exhausted";exit 2
