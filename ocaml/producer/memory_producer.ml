(* SPDX-License-Identifier: BSD-3-Clause
   Untrusted memory CFG producer. Search is independent of traversal capacities;
   publication requires the selected extracted byte checker to accept. *)
open Cfg_producer_kernel
open Big_int_Z
open Cfg_producer_common
module Search = Cfg_order_search
let pc (a,_) = a.order_value_core.value_pc
let finite (a,m) = finite_value a,m
let get xs i = try Some(List.nth xs (int_of_big_int i)) with _->None
let evidence rows coverage = {annotation_count=z(List.length rows);entry_reference=zero_big_int;
 annotation_at=get rows;coverage_at=get coverage}
let outputs p a = match memory_cfg_outputs p a with Some xs->xs|None->unknown "unsupported memory value transfer"
let value_search input p =
 let code=List.filter_map (fun (pc,ins)->match ins with MemoryCfgOrder i->Some(pc,i)|_->None) input.memory_input_code in
 let thresholds=order_program_thresholds code in
 let merge_cell a b = match a,b with
 |InitializedWord x,InitializedWord y->InitializedWord(value_widen_thresholds thresholds x y)
 |_->cell_join a b in
 let rec insert a = function
 |[]->[a]
 |b::rest when order_value_same (fst b) (fst a)->
   (Search.freeze(order_value_merge thresholds (fst b) (fst a)),List.map2 merge_cell (snd b) (snd a))::rest
 |b::rest->b::insert a rest in
 let rec loop rows =
   let next=List.fold_left(fun acc a->List.fold_left(fun acc b->insert b acc) acc (outputs p a)) rows rows in
   if List.length rows=List.length next && List.for_all2 (fun a b->memory_cfg_included a b && memory_cfg_included b a) rows next then rows
   else loop next in
 let rows=loop [p.memory_cfg_entry] in
 let coverage=List.map(fun a->List.map(fun b->Some(find_cover memory_cfg_included rows b))(outputs p a)) rows in
 let proof=evidence rows coverage in
 if not(check_invariant (memory_cfg_ops p) () proof) then unknown "memory value closure failed";
 rows,coverage,proof,code
let count_search p rows proof code sites =
 let ordinary=order_code_image code in
 let singles,pairs=List.partition(fun t->List.length t=1) affine_candidates in
 let scale=z(List.length sites)in
 let scaled=if le_big_int scale(z 2)then []else List.map(List.map(fun(r,c)->r,mult_big_int scale c))singles in
 let candidates=[]::singles @ scaled @ Search.reset_candidates ordinary (List.map fst rows) @ pairs in
 let rec search remaining = function
 |[]->unknown "no memory affine potential in candidate family"
 |_ when remaining=0->unknown "memory potential candidate budget exhausted"
 |raw::rest->
   let terms=affine_normalize raw in
   let edges=List.concat_map(fun a->match memory_affine_effects p terms a with
     |None->unknown "unsupported memory potential transfer"
     |Some es->List.map(fun(delta,dst)->pc a,dst,add_big_int delta(potential_charge sites(pc a))) es) rows in
   let vertices=List.map pc rows @ List.map(fun(_,dst,_)->dst) edges in
   let candidate=match Search.solve vertices (affine_seed terms(List.map(fun(a,_)->a.order_value_core)rows)) edges with
   |None->None
   |Some offsets->let upper=max_big_int zero_big_int(add_big_int
       (affine_upper terms (fst p.memory_cfg_entry).order_value_core.value_registers)
       (potential_offset offsets(pc p.memory_cfg_entry))) in
     if memory_potential_check p proof sites terms offsets upper then Some(terms,offsets,upper) else None in
   match candidate with Some x->x|None->search(remaining-1)rest in
 let terms,offsets,upper=search 256 candidates in
 let edges=List.concat_map(fun a->if List.exists(eq_big_int(pc a))sites then [] else
   List.map(fun b->pc a,pc b,unit_big_int)(outputs p a)) rows in
 let ranks=match Search.solve (List.map pc rows @ List.map(fun(_,dst,_)->dst)edges) [] edges with
 |None->unknown "no memory control progress ranks"|Some r->r in
 let cap=List.fold_left(fun c (_,r)->max_big_int c r)zero_big_int ranks in
 if not(memory_progress_check p proof sites ranks cap)then unknown "memory progress validation failed";
 terms,offsets,upper,ranks,cap
let produce input sites bridge =
 let problem=memory_diagnostic_problem input in
 let rows,value_coverage,proof,code=value_search input problem.memory_local_program in
 let terms,offsets,upper,ranks,rank_cap=count_search problem.memory_local_program rows proof code sites in
 let annotations=Hashtbl.create 128 and refs=Hashtbl.create 128 and pending=Queue.create() in
 let size=ref 0 in
 let insert a =
   let found=ref None in for i=0 to !size-1 do
     if !found=None && memory_annotation_included a (Hashtbl.find annotations i)then found:=Some i done;
   match !found with Some i->i|None->let i= !size in incr size;Hashtbl.add annotations i a;Queue.add i pending;i in
 let entry=insert problem.memory_local_entry in
 while not(Queue.is_empty pending)do
   let i=Queue.take pending in
   match memory_local_successors problem(Hashtbl.find annotations i)with
   |None->unknown "unsupported memory pipeline transfer"
   |Some xs->Hashtbl.add refs i(List.map(Option.map(fun a->z(insert a)))xs)
 done;
 let annotations=Array.init !size(Hashtbl.find annotations)and coverage=Array.init !size(Hashtbl.find refs)in
 let sink= !size in let project i=if memory_local_terminal problem annotations.(i)then sink else i in
 let capacity=cfg_total_round_capacity upper rank_cap in
 let delay=input.memory_input_parameters.local_machine_delay in
 let miss=max_big_int unit_big_int(div_big_int(add_big_int delay.qnum(pred_big_int delay.qden))delay.qden)in
 let edges=ref [] and edge_id=ref 0 in
 let dimensions=Array.mapi(fun i a->match memory_local_timing_successors problem a with
 |None->unknown "unsupported memory timing transfer"
 |Some xs->List.map2(fun(_,label)target->
   let target=match target with Some n->int_of_big_int n|None->unknown "missing memory timing coverage"in
   let edge= !edge_id in incr edge_id;
   edges:={flow_source=z(project i);flow_target=z(project target);flow_capacity=capacity;
     flow_cost=(match label with LocalCacheMiss->miss|_->unit_big_int)}::!edges;z edge)xs coverage.(i))annotations in
 let graph={flow_vertices=z(sink+1);flow_entry=z(project entry);flow_exit=z sink;flow_edges=List.rev !edges}in
 let lp=solve_glpk bridge graph in
 let certificate={memory_certificate_entry=z entry;
 memory_certificate_annotations=Array.to_list(Array.map(fun(a,c)->finite a,c)annotations);
 memory_certificate_coverage=Array.to_list coverage;memory_certificate_dimensions=Array.to_list dimensions;
 memory_certificate_projection=List.init !size(fun i->z(project i));
 memory_certificate_value_entry=zero_big_int;memory_certificate_value_rows=List.map finite rows;
 memory_certificate_value_coverage=value_coverage;memory_certificate_sites=sites;memory_certificate_terms=terms;
 memory_certificate_offsets=offsets;memory_certificate_upper=upper;memory_certificate_ranks=ranks;
 memory_certificate_rank_cap=rank_cap;memory_certificate_flow=graph;memory_certificate_lp=lp}in
 (match memory_diagnostic_finite input certificate with MemoryAccepted _->()|_->unknown "generated memory evidence failed validation");
 Printf.eprintf "GLPK memory evidence: values=%d annotations=%d edges=%d count=%s bound=%s/%s\n"
 (List.length rows)!size !edge_id(string_of_big_int upper)(string_of_big_int lp.flow_claimed.qnum)(string_of_big_int lp.flow_claimed.qden);
 certificate
let ()=try
 let rec flags lr assembly = function
 |"--lr"::rest->flags true assembly rest
 |"--assembly"::rest->flags lr true rest
 |rest->lr,assembly,Array.of_list(Sys.argv.(0)::rest)in
 let lr,assembly,args=flags false false(List.tl(Array.to_list Sys.argv))in
 if Array.length args<>6 then unknown "usage: memory-producer [--lr] [--assembly] PROGRAM MODEL COUNT_PCS CERTIFICATE GLPK_BRIDGE";
 let program_bytes=chars(read args.(1))and model_bytes=chars(read args.(2))in
 let input,model_tokens,packet_tokens=if lr then
 match (if assembly then memory_source_lr_decode_inputs else memory_lr_decode_inputs) program_bytes model_bytes with
 |NumericInputDecoded(input,(theta,rho))->
   let model={memory_lr_capacity=input.memory_input_parameters.local_machine_capacity;
     memory_lr_theta=theta;memory_lr_rho=rho;memory_lr_region=input.memory_input_region;
     memory_lr_budget=input.memory_input_address_budget}in
   memory_lr_diagnostic_input input theta rho,memory_lr_model_tokens model,memory_lr_packet_tokens
 |_->unknown "unsupported or invalid independent memory LR inputs"
 else match (if assembly then memory_source_decode_inputs else memory_decode_inputs) program_bytes model_bytes with
 |NumericInputDecoded input->input,memory_model_tokens input.memory_input_parameters input.memory_input_region input.memory_input_address_budget,memory_packet_tokens
 |_->unknown "unsupported or invalid independent memory inputs"in
 let sites=if args.(3)="all"then List.map fst input.memory_input_code else String.split_on_char ',' args.(3)|>List.map big_int_of_string in
 let certificate=produce input sites args.(5)in
 let packet={memory_packet_program=memory_program_tokens input.memory_input_exit input.memory_input_code;
 memory_packet_model=model_tokens;memory_packet_certificate=certificate}in
 let text=String.concat " "(List.map string_of_big_int(packet_tokens packet))^"\n"in
 if lr then(match (if assembly then memory_source_lr_diagnostic_bytes else memory_lr_diagnostic_bytes) collecting_default_limits program_bytes model_bytes(chars text)with
 |LRAccepted _->()|_->unknown "generated memory evidence failed LR byte validation")
 else(match (if assembly then memory_source_diagnostic_bytes else memory_diagnostic_bytes) collecting_default_limits program_bytes model_bytes(chars text)with
 |MemoryAccepted _->()|_->unknown "generated memory evidence failed local byte validation");
 let target=args.(4)in let tmp=Filename.temp_file ~temp_dir:(Filename.dirname target)".wcetac-memory-"".tmp"in
 Fun.protect ~finally:(fun()->try Sys.remove tmp with Sys_error _->())(fun()->write tmp text;Sys.rename tmp target)
 with Failure s|Sys_error s|Invalid_argument s->Printf.eprintf "UNKNOWN: %s\n"s;exit 2
 |Stack_overflow|Out_of_memory->prerr_endline "UNKNOWN: producer resources exhausted";exit 2
