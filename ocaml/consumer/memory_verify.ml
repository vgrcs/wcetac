(* SPDX-License-Identifier: BSD-3-Clause; I/O wrapper only, no producer linkage. *)
open Memory_verified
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
let read p = let c=open_in_bin p in Fun.protect ~finally:(fun ()->close_in_noerr c)
 (fun ()->let n=in_channel_length c in if n>1048576 then failwith "document limit";
 let s=really_input_string c n in List.init n (String.get s))
let () = try
 let statistics, argv = statistics_args () in
 if Array.length argv<>4 then failwith "usage: memory-verify [--statistics] PROGRAM MODEL CERTIFICATE";
 let result, work = memory_diagnostic_bytes_work collecting_default_limits (read argv.(1)) (read argv.(2)) (read argv.(3)) in
 if statistics then report_work work;
 match result with
 |MemoryAccepted q->Printf.printf "PROFILE=cfg-memory-local-v3\nCHECK_RESULT=Accepted\nACCEPTED_BOUND=%s/%s\n" (Big_int_Z.string_of_big_int q.qnum) (Big_int_Z.string_of_big_int q.qden); Printf.printf "Accepted %s/%s profile=cfg-memory-local-v3\n" (Big_int_Z.string_of_big_int q.qnum) (Big_int_Z.string_of_big_int q.qden)
 |MemoryInvalidEvidence _->print_endline "PROFILE=cfg-memory-local-v3\nCHECK_RESULT=InvalidEvidence"; prerr_endline "InvalidEvidence";exit 1
 |MemoryUnknown _->print_endline "PROFILE=cfg-memory-local-v3\nCHECK_RESULT=Unknown"; prerr_endline "Unknown";exit 2
 with Failure s|Sys_error s->Printf.eprintf "Unknown: %s\n" s;exit 2
 |Stack_overflow|Out_of_memory->prerr_endline "Unknown: resources exhausted";exit 2
