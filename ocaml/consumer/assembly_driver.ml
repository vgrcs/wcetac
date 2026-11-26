(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   I/O-only wrapper: all parsing, admission, binding and semantic checking are
   extracted. Runtime exceptions fail closed. No producer is invoked here. *)
open Assembly_consumer
open Big_int_Z

exception Input_limit

let chars text = List.init (String.length text) (String.get text)

let read_bounded path limit =
  let channel = open_in_bin path in
  Fun.protect ~finally:(fun () -> close_in_noerr channel) (fun () ->
    let buffer = Buffer.create 4096 in
    let chunk = Bytes.create 4096 in
    let rec read count =
      let size = input channel chunk 0 4096 in
      if size = 0 then Buffer.contents buffer else
      let next = add_big_int count (big_int_of_int size) in
      if gt_big_int next limit then raise Input_limit;
      Buffer.add_subbytes buffer chunk 0 size;
      read next in
    chars (read zero_big_int))

let print_work work =
  List.iter (fun (name,value) -> Printf.printf "%s=%s\n" name (string_of_big_int value))
    ["ANNOTATION_VISITS",work.collecting_indexed_annotation_visits;
     "COVERAGE_VISITS",work.collecting_indexed_coverage_visits;
     "COUNT_VISITS",work.collecting_indexed_count_visits;
     "PROJECTION_VISITS",work.collecting_indexed_projection_visits;
     "FLOW_VISITS",work.collecting_indexed_flow_visits]

let unknown reason =
  Printf.printf "PROFILE=collecting-assembly-local-v1\nCHECK_RESULT=Unknown\nREASON=%s\n" reason;
  exit 2

let () =
  if Array.length Sys.argv <> 4 then begin
    prerr_endline "usage: wcetac-assembly-checker SOURCE MODEL CERTIFICATE";
    exit 2
  end;
  try
    let limits = collecting_default_limits in
    let program = read_bounded Sys.argv.(1) limits.collecting_document_limit in
    let model = read_bounded Sys.argv.(2) limits.collecting_document_limit in
    let certificate = read_bounded Sys.argv.(3) limits.collecting_document_limit in
    let result,work = collecting_assembly_check_bytes_with_work limits program model certificate in
    print_endline "PROFILE=collecting-assembly-local-v1";
    print_work work;
    match result with
    | CollectingAccepted bound ->
        Printf.printf "CHECK_RESULT=Accepted\nACCEPTED_BOUND=%s/%s\n"
          (string_of_big_int bound.qnum) (string_of_big_int bound.qden)
    | CollectingInvalidEvidence -> print_endline "CHECK_RESULT=InvalidEvidence"; exit 1
    | CollectingUnknown -> print_endline "CHECK_RESULT=Unknown"; exit 2
  with
  | Input_limit -> unknown "document byte budget exhausted"
  | Sys_error reason -> unknown reason
  | Stack_overflow -> unknown "runtime stack budget exhausted"
  | Out_of_memory -> unknown "runtime memory budget exhausted"
  | exn -> unknown (Printexc.to_string exn)
