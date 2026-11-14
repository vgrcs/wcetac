(* SPDX-License-Identifier: BSD-3-Clause; I/O wrapper only, no producer linkage. *)
open Memory_verified
let read p = let c=open_in_bin p in Fun.protect ~finally:(fun ()->close_in_noerr c)
 (fun ()->let n=in_channel_length c in if n>1048576 then failwith "document limit";
 let s=really_input_string c n in List.init n (String.get s))
let () = try
 if Array.length Sys.argv<>4 then failwith "usage: memory-verify PROGRAM MODEL CERTIFICATE";
 match memory_diagnostic_bytes collecting_default_limits (read Sys.argv.(1)) (read Sys.argv.(2)) (read Sys.argv.(3)) with
 |MemoryAccepted q->Printf.printf "PROFILE=cfg-memory-local-v3\nCHECK_RESULT=Accepted\nACCEPTED_BOUND=%s/%s\n" (Big_int_Z.string_of_big_int q.qnum) (Big_int_Z.string_of_big_int q.qden); Printf.printf "Accepted %s/%s profile=cfg-memory-local-v3\n" (Big_int_Z.string_of_big_int q.qnum) (Big_int_Z.string_of_big_int q.qden)
 |MemoryInvalidEvidence _->print_endline "PROFILE=cfg-memory-local-v3\nCHECK_RESULT=InvalidEvidence"; prerr_endline "InvalidEvidence";exit 1
 |MemoryUnknown _->print_endline "PROFILE=cfg-memory-local-v3\nCHECK_RESULT=Unknown"; prerr_endline "Unknown";exit 2
 with Failure s|Sys_error s->Printf.eprintf "Unknown: %s\n" s;exit 2
 |Stack_overflow|Out_of_memory->prerr_endline "Unknown: resources exhausted";exit 2
