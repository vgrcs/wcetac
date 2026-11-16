(* SPDX-License-Identifier: BSD-3-Clause; untrusted CFG evidence production. *)
open Cfg_producer_kernel
open Big_int_Z
open Cfg_producer_common
let produce input sites bridge =
 let problem=cfg_finite_problem input in
 let initial=cfg_finite_value_meaning input.cfg_input_region in
 let program=order_code_image input.cfg_input_code in
 let rows=match Cfg_order_search.values (order_program_thresholds input.cfg_input_code) program input.cfg_input_exit initial with
 |Some rows->rows|None->unknown "value invariant search failed" in
 let w=match Cfg_order_search.potential ~scale:(z(List.length sites)) program input.cfg_input_exit initial rows sites (z 256) with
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
 let rec flags lr assembly = function
 |"--lr"::rest->flags true assembly rest
 |"--assembly"::rest->flags lr true rest
 |rest->lr,assembly,Array.of_list(Sys.argv.(0)::rest) in
 let lr,assembly,args=flags false false(List.tl(Array.to_list Sys.argv)) in
 if Array.length args<>6 then unknown "usage: cfg-producer [--lr] [--assembly] PROGRAM MODEL COUNT_PCS CERTIFICATE GLPK_BRIDGE";
 let program_bytes=chars(read args.(1)) and model_bytes=chars(read args.(2)) in
 let input,model_tokens,packet_tokens=if lr then
   match (if assembly then cfg_source_lr_decode_inputs else cfg_lr_decode_inputs) program_bytes model_bytes with
   |NumericInputDecoded (input,(theta,rho))->
     (* Reuse search with the proved LR label charge, not an actual-response
        latency assumption. Only LR byte validation authorizes publication. *)
     let model={cfg_lr_capacity=input.cfg_input_parameters.local_machine_capacity;
       cfg_lr_theta=theta;cfg_lr_rho=rho;cfg_lr_region=input.cfg_input_region} in
     cfg_lr_diagnostic_input input theta rho,cfg_lr_model_tokens model,cfg_lr_packet_tokens
   |_->unknown "unsupported or invalid independent LR inputs"
 else match (if assembly then cfg_source_decode_inputs else cfg_decode_inputs) program_bytes model_bytes with
   |NumericInputDecoded input->input,cfg_model_tokens input.cfg_input_parameters input.cfg_input_region,cfg_packet_tokens
   |_->unknown "unsupported or invalid independent inputs" in
 let sites=if args.(3)="all" then List.map fst input.cfg_input_code else String.split_on_char ',' args.(3) |> List.map big_int_of_string in
 let certificate=produce input sites args.(5) in
 let packet={cfg_packet_program=cfg_program_tokens input.cfg_input_exit input.cfg_input_code;
 cfg_packet_model=model_tokens;cfg_packet_certificate=certificate} in
 let text=String.concat " " (List.map string_of_big_int (packet_tokens packet))^"\n" in
 if lr then (match (if assembly then cfg_source_lr_diagnostic_bytes else cfg_lr_diagnostic_bytes) collecting_default_limits program_bytes model_bytes (chars text) with
 |LRAccepted _->()|_->unknown "generated evidence failed independent LR validation")
 else if assembly then (match cfg_source_diagnostic_bytes collecting_default_limits program_bytes model_bytes (chars text) with
 |CfgAccepted _->()|_->unknown "generated evidence failed independent assembly validation");
 let target=args.(4) in let tmp=Filename.temp_file ~temp_dir:(Filename.dirname target) ".wcetac-cert-" ".tmp" in
 Fun.protect ~finally:(fun ()->try Sys.remove tmp with Sys_error _->()) (fun ()->write tmp text;Sys.rename tmp target)
 with Failure s|Sys_error s|Invalid_argument s->Printf.eprintf "UNKNOWN: %s\n" s;exit 2
 |Stack_overflow|Out_of_memory->prerr_endline "UNKNOWN: producer resources exhausted";exit 2
