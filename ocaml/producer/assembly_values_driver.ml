(* SPDX-License-Identifier: BSD-3-Clause
   Experimental value-analysis I/O. Soundness is for the decoded typed image;
   the source adapter has a separate accepted-source correspondence theorem.
   Initial r0 is supplied; r1..r14 range over all words, Z is explicitly supplied. *)
open Assembly_values
open Big_int_Z

let unknown reason = Printf.printf "RESULT=Unknown\nREASON=%s\n" reason; exit 2
let number s = big_int_of_string s
let show = string_of_big_int
let () =
  if Array.length Sys.argv <> 6 then begin
    prerr_endline "usage: wcetac-assembly-values SOURCE R0_LO R0_HI ZERO_FLAG ANALYSIS_ROUNDS";
    exit 2
  end;
  try
    let lo = number Sys.argv.(2) and hi = number Sys.argv.(3) in
    let zero = match Sys.argv.(4) with "0" -> false | "1" -> true | _ -> unknown "zero flag must be 0 or 1" in
    let fuel = number Sys.argv.(5) in
    if lt_big_int lo value_top.interval_lower || gt_big_int hi value_top.interval_upper ||
       gt_big_int lo hi || sign_big_int fuel < 0 then unknown "invalid initial interval or analysis budget";
    let channel = open_in_bin Sys.argv.(1) in
    let text = Fun.protect ~finally:(fun () -> close_in_noerr channel)
      (fun () -> let n = in_channel_length channel in
        if n > 1048576 then unknown "source exceeds byte budget";
        really_input_string channel n) in
    match loop_load_source (List.init (String.length text) (String.get text)) with
    | None -> unknown "source is malformed or outside the supported subset"
    | Some code ->
      let program = loop_code_image code in
      let terminal = mult_int_big_int 4 (big_int_of_int (List.length code)) in
      let initial = {value_pc=zero_big_int; value_zero=zero;
        value_registers=(fun k -> if eq_big_int k zero_big_int then
          {interval_lower=lo; interval_upper=hi} else value_top)} in
      match value_analyze_thresholds fuel (value_program_thresholds code) program terminal initial with
      | None -> unknown "no checked invariant within analysis budget, or unsupported transition"
      | Some rows ->
        if not (value_check program terminal initial rows) then failwith "internal closure check failed";
        print_endline "RESULT=InductiveInvariant";
        print_endline "SCOPE=decoded-sequential-register-program";
        Printf.printf "ROWS=%d\n" (List.length rows);
        List.iter (fun a ->
          Printf.printf "PC=%s Z=%d" (show a.value_pc) (if a.value_zero then 1 else 0);
          for k = 0 to 14 do
            let b = a.value_registers (big_int_of_int k) in
            Printf.printf " r%d=[%s,%s]" k (show b.interval_lower) (show b.interval_upper)
          done; print_newline ()) rows
  with exn -> unknown (Printexc.to_string exn)
