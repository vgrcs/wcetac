(* SPDX-License-Identifier: BSD-3-Clause
   I/O for the extracted, recognized-loop symbolic product checker. *)
open Big_int_Z
open Assembly_product
let stop result reason = Printf.printf "RESULT=%s\nREASON=%s\n" result reason;exit 2
let () = try
  if Array.length Sys.argv<>6 && Array.length Sys.argv<>7 then
    stop "Unknown" "usage: wcetac-assembly-product-bound SOURCE N_LO N_HI M_LO M_HI [BOUND]";
  let nl=big_int_of_string Sys.argv.(2) and nh=big_int_of_string Sys.argv.(3) in
  let ml=big_int_of_string Sys.argv.(4) and mh=big_int_of_string Sys.argv.(5) in
  let bound=if Array.length Sys.argv=7 then big_int_of_string Sys.argv.(6) else mult_big_int nh mh in
  let ch=open_in_bin Sys.argv.(1) in
  let source=Fun.protect ~finally:(fun ()->close_in_noerr ch) (fun () ->
    let n=in_channel_length ch in if n>1048576 then stop "Unknown" "source exceeds byte budget";
    let text=really_input_string ch n in List.init n (String.get text)) in
  if not (product_source_admit source) then stop "Unknown" "source does not match the proved reset-loop profile";
  if not (product_input_check source nl nh ml mh bound) then
    stop "InvalidEvidence" "positive Word32 input intervals or product upper bound check failed";
  Printf.printf "RESULT=SymbolicProductBound\nPROFILE=positive-input-reset-loop-v1\nINITIAL_PC=0\nCOUNT_PC=4\nFORMULA=initial(r0)*initial(r2)\nBOUND=%s\nTERMINATION=proved\nR0_INTERVAL=%s,%s\nR2_INTERVAL=%s,%s\nOTHER_REGISTERS=unconstrained\nINITIAL_FLAGS=unconstrained\n"
    (string_of_big_int bound) (string_of_big_int nl) (string_of_big_int nh)
    (string_of_big_int ml) (string_of_big_int mh)
with exn -> stop "Unknown" (Printexc.to_string exn)
