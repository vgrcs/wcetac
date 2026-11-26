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
