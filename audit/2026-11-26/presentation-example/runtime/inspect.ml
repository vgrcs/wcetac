open Cfg_producer_kernel
open Big_int_Z
open Cfg_producer_common
let () =
 let input,theta,rho=match cfg_source_lr_decode_inputs (chars(read Sys.argv.(1))) (chars(read Sys.argv.(2))) with NumericInputDecoded (i,(t,r))->i,t,r | _->failwith "input" in
 let text=String.trim(read Sys.argv.(3)) in
 let tokens=String.split_on_char ' ' text |> List.filter((<>) "") |> List.map big_int_of_string in
 let packet=match fst(cfg_lr_decode_packet_tokens_work tokens) with NumericInputDecoded p->p |_->failwith "packet" in
 let cert=packet.cfg_packet_certificate in
 let annotations=Array.of_list(List.map(fun(v,c)->cfg_finite_value_meaning v,c)cert.cfg_certificate_annotations) in
 let problem=cfg_finite_problem(cfg_lr_diagnostic_input input theta rho) in
 print_endline "source\tordinal\tlabel\ttarget\tedge\tinclusion\tcharge_num\tcharge_den\tcost";
 Array.iteri(fun source a->match cfg_local_timing_successors problem a with None->failwith "successor" |Some outputs->
 List.iteri(fun ordinal (b,label)->
 let target=match List.nth(List.nth cert.cfg_certificate_coverage source)ordinal with Some x->int_of_big_int x|_->failwith "coverage" in
 let dim=int_of_big_int(List.nth(List.nth cert.cfg_certificate_dimensions source)ordinal) in
 let e=List.nth cert.cfg_certificate_flow.flow_edges dim in
 let charge=local_round_charge (cfg_lr_diagnostic_input input theta rho).cfg_input_parameters.local_machine_delay label in
 Printf.printf "%d\t%d\t%s\t%d\t%d\t%b\t%s\t%s\t%s\n" source ordinal
 (match label with LocalNoAccess->"NoAccess"|LocalCacheHit->"Hit"|LocalCacheMiss->"Miss") target dim
 (cfg_annotation_included b annotations.(target)) (string_of_big_int charge.qnum) (string_of_big_int charge.qden) (string_of_big_int e.flow_cost)
 )outputs) annotations
