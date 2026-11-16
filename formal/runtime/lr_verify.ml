(* SPDX-License-Identifier: BSD-3-Clause; file I/O and result presentation only. *)
open Lr_verified
let read path =
 let channel = open_in_bin path in
 Fun.protect ~finally:(fun () -> close_in_noerr channel)
 (fun () -> let size = in_channel_length channel in
 if size > 1048576 then failwith "document limit";
 let text = really_input_string channel size in List.init size (String.get text))
let () = try
 if Array.length Sys.argv <> 5 then
   failwith "usage: lr-verify cfg|memory PROGRAM MODEL CERTIFICATE";
 let profile, checker = match Sys.argv.(1) with
 | "cfg" -> "cfg-lr-v3", cfg_lr_diagnostic_bytes
 | "memory" -> "cfg-memory-lr-v3", memory_lr_diagnostic_bytes
 | _ -> failwith "unsupported profile" in
 let result = checker collecting_default_limits (read Sys.argv.(2))
   (read Sys.argv.(3)) (read Sys.argv.(4)) in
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
