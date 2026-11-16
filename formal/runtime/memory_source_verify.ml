(* SPDX-License-Identifier: BSD-3-Clause; I/O only, verified source decoding. *)
open Memory_source_verified
let read p=let c=open_in_bin p in Fun.protect ~finally:(fun()->close_in_noerr c)(fun()->
 let n=in_channel_length c in if n>1048576 then failwith "document limit";
 let s=really_input_string c n in List.init n(String.get s))
let ()=try
 let lr=Array.length Sys.argv>1 && Sys.argv.(1)="--lr"in
 let args=if lr then Array.sub Sys.argv 1(Array.length Sys.argv-1)else Sys.argv in
 if Array.length args<>4 then failwith "usage: memory-source-verify [--lr] SOURCE MODEL CERTIFICATE";
 let source=read args.(1)and model=read args.(2)and cert=read args.(3)in
 let result=if lr then memory_source_lr_diagnostic_bytes collecting_default_limits source model cert
 else match memory_source_diagnostic_bytes collecting_default_limits source model cert with
 |MemoryAccepted q->LRAccepted q|MemoryInvalidEvidence p->LRInvalidEvidence p|MemoryUnknown p->LRUnknown p in
 Printf.printf "PROFILE=%s\n"(if lr then "cfg-memory-assembly-lr-v3"else "cfg-memory-assembly-local-v3");
 match result with
 |LRAccepted q->Printf.printf "CHECK_RESULT=Accepted\nACCEPTED_BOUND=%s/%s\n"(Big_int_Z.string_of_big_int q.qnum)(Big_int_Z.string_of_big_int q.qden)
 |LRInvalidEvidence _->print_endline "CHECK_RESULT=InvalidEvidence";exit 1
 |LRUnknown _->print_endline "CHECK_RESULT=Unknown";exit 2
 with Failure s|Sys_error s->Printf.eprintf "Unknown: %s\n"s;exit 2
 |Out_of_memory|Stack_overflow->prerr_endline "Unknown: resources exhausted";exit 2
