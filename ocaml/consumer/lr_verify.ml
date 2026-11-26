(* SPDX-License-Identifier: BSD-3-Clause; file I/O and result presentation only. *)
open Lr_verified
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
let read path =
 let channel = open_in_bin path in
 Fun.protect ~finally:(fun () -> close_in_noerr channel)
 (fun () -> let size = in_channel_length channel in
 if size > 1048576 then failwith "document limit";
 let text = really_input_string channel size in List.init size (String.get text))
let () = try
 let statistics, argv = statistics_args () in
 if Array.length argv <> 5 then
   failwith "usage: lr-verify cfg|memory [--statistics] PROGRAM MODEL CERTIFICATE";
 let profile, checker = match argv.(1) with
 | "cfg" -> "cfg-lr-v3", cfg_lr_diagnostic_bytes_work
 | "memory" -> "cfg-memory-lr-v3", memory_lr_diagnostic_bytes_work
 | _ -> failwith "unsupported profile" in
 let result, work = checker collecting_default_limits (read argv.(2))
   (read argv.(3)) (read argv.(4)) in
 if statistics then report_work work;
 Printf.printf "PROFILE=%s\n" profile;
 match result with
 | LRAccepted q -> Printf.printf "CHECK_RESULT=Accepted\nACCEPTED_BOUND=%s/%s\n"
     (Big_int_Z.string_of_big_int q.qnum) (Big_int_Z.string_of_big_int q.qden)
 | LRInvalidEvidence _ -> print_endline "CHECK_RESULT=InvalidEvidence"; exit 1
 | LRUnknown _ -> print_endline "CHECK_RESULT=Unknown"; exit 2
 with Failure message | Sys_error message ->
   Printf.eprintf "Unknown: %s\n" message; exit 2
 | Stack_overflow | Out_of_memory ->
   prerr_endline "Unknown: resources exhausted"; exit 2
