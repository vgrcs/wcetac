(* SPDX-License-Identifier: BSD-3-Clause; I/O only, verified source decoding. *)
open Memory_source_verified
let statistics_args () =
 let statistics = Array.exists ((=) "--statistics") Sys.argv in
 let args = Array.of_list (List.filter ((<>) "--statistics") (Array.to_list Sys.argv)) in
 statistics, args
let report_work w =
 let v = w.consumer_validation in
 print_endline "WORK_SCOPE=structural-invocations-v1";
 print_endline "WORK_EXCLUDES=source-frontend,domain-internals,arithmetic-bit-costs,runtime-io";
 List.iter (fun (name,value) -> Printf.printf "WORK_%s=%s\n" name (Big_int_Z.string_of_big_int value))
 ["DOCUMENTS",w.consumer_documents; "DECODING",w.consumer_decoding;
  "BUDGET",w.consumer_budget; "BINDING",w.consumer_binding;
  "SHAPE",v.validation_shape; "PREPARATION",v.validation_preparation;
  "ENTRY_CHECKS",v.validation_entry_checks; "PIPELINE",v.validation_pipeline;
  "VALUES",v.validation_values; "COUNT_ROWS",v.validation_count_rows;
  "TIMING_ROWS",v.validation_timing_rows; "CAPACITY_EDGES",v.validation_capacity_edges;
  "LP",v.validation_lp; "TOTAL",consumer_units w]
let read p=let c=open_in_bin p in Fun.protect ~finally:(fun()->close_in_noerr c)(fun()->
 let n=in_channel_length c in if n>1048576 then failwith "document limit";
 let s=really_input_string c n in List.init n(String.get s))
let ()=try
 let statistics, argv = statistics_args () in
 let lr=Array.length argv>1 && argv.(1)="--lr"in
 let args=if lr then Array.sub argv 1(Array.length argv-1)else argv in
 if Array.length args<>4 then failwith "usage: memory-source-verify [--statistics] [--lr] SOURCE MODEL CERTIFICATE";
 let source=read args.(1)and model=read args.(2)and cert=read args.(3)in
 let result, work = if lr then memory_source_lr_diagnostic_bytes_work collecting_default_limits source model cert
 else let result, work = memory_source_diagnostic_bytes_work collecting_default_limits source model cert in
 (match result with
 |MemoryAccepted q->LRAccepted q|MemoryInvalidEvidence p->LRInvalidEvidence p|MemoryUnknown p->LRUnknown p),work in
 if statistics then report_work work;
 Printf.printf "PROFILE=%s\n"(if lr then "cfg-memory-assembly-lr-v3"else "cfg-memory-assembly-local-v3");
 match result with
 |LRAccepted q->Printf.printf "CHECK_RESULT=Accepted\nACCEPTED_BOUND=%s/%s\n"(Big_int_Z.string_of_big_int q.qnum)(Big_int_Z.string_of_big_int q.qden)
 |LRInvalidEvidence _->print_endline "CHECK_RESULT=InvalidEvidence";exit 1
 |LRUnknown _->print_endline "CHECK_RESULT=Unknown";exit 2
 with Failure s|Sys_error s->Printf.eprintf "Unknown: %s\n"s;exit 2
 |Out_of_memory|Stack_overflow->prerr_endline "Unknown: resources exhausted";exit 2
