(* SPDX-License-Identifier: BSD-3-Clause
   Untrusted proposal driver; all successful results pass the extracted
   source-facing affine checker. Value/count/progress budgets are separate. *)
open Assembly_potential
open Big_int_Z
let unknown reason = Printf.printf "RESULT=Unknown\nREASON=%s\n" reason; exit 2
let number = big_int_of_string
let show = string_of_big_int
let z = big_int_of_int
let valid_interval index lo hi =
  sign_big_int index >= 0 && lt_big_int index (z 15) &&
  ge_big_int lo value_top.interval_lower && le_big_int hi value_top.interval_upper && le_big_int lo hi
let () =
  if Array.length Sys.argv < 9 then begin
    prerr_endline "usage: wcetac-assembly-counts SOURCE REGISTER LO HI ZERO_FLAG VALUE_ROUNDS COUNT_PCS POTENTIAL_ROUNDS [PROGRESS_ROUNDS] [--candidate-budget N] [--initial REGISTER LO HI]";
    exit 2
  end;
  try
    let index = number Sys.argv.(2) in
    let lo = number Sys.argv.(3) and hi = number Sys.argv.(4) in
    if not (valid_interval index lo hi) then unknown "invalid initial interval or register";
    let initial_intervals = ref [index,{interval_lower=lo; interval_upper=hi}] in
    let flag = match Sys.argv.(5) with "0" -> false | "1" -> true | _ -> unknown "invalid zero flag" in
    let value_fuel = number Sys.argv.(6) and potential_fuel = number Sys.argv.(8) in
    let sites = List.map number (String.split_on_char ',' Sys.argv.(7)) in
    let progress_fuel = ref None and candidate_budget = ref affine_default_budget in
    let next = ref 9 in
    if !next < Array.length Sys.argv && not (String.starts_with ~prefix:"--" Sys.argv.(!next)) then begin
      progress_fuel := Some (number Sys.argv.(!next)); incr next
    end;
    while !next < Array.length Sys.argv do
      match Sys.argv.(!next) with
      | "--candidate-budget" when !next+1 < Array.length Sys.argv ->
          candidate_budget := number Sys.argv.(!next+1); next := !next+2
      | "--initial" when !next+3 < Array.length Sys.argv ->
          let r = number Sys.argv.(!next+1) and l = number Sys.argv.(!next+2) and h = number Sys.argv.(!next+3) in
          if not (valid_interval r l h) || List.exists (fun (s,_) -> eq_big_int r s) !initial_intervals then
            unknown "invalid or repeated initial register";
          initial_intervals := (r,{interval_lower=l; interval_upper=h}) :: !initial_intervals;
          next := !next+4
      | _ -> unknown "invalid command-line option"
    done;
    (match !progress_fuel with Some n when sign_big_int n < 0 -> unknown "invalid progress budget" | _ -> ());
    if sign_big_int value_fuel < 0 || sign_big_int potential_fuel < 0 || sign_big_int !candidate_budget < 0 then
      unknown "invalid analysis or candidate budget";
    let channel = open_in_bin Sys.argv.(1) in
    let source = Fun.protect ~finally:(fun () -> close_in_noerr channel) (fun () ->
      let n = in_channel_length channel in
      if n > 1048576 then unknown "source exceeds byte budget";
      let text = really_input_string channel n in List.init n (String.get text)) in
    match loop_load_source source with
    | None -> unknown "source is malformed or outside supported subset"
    | Some code ->
      if not (List.for_all (fun site -> List.exists (fun (pc,_) -> eq_big_int pc site) code) sites) then
        unknown "count site is not an instruction";
      let program = loop_code_image code in
      let terminal = mult_int_big_int 4 (z (List.length code)) in
      let initial = {value_pc=zero_big_int; value_zero=flag; value_registers=(fun k ->
        match List.find_opt (fun (r,_) -> eq_big_int r k) !initial_intervals with
        | Some (_,range) -> range | None -> value_top)} in
      match value_analyze_thresholds value_fuel (value_program_thresholds code) program terminal initial with
      | None -> unknown "no checked value invariant within analysis budget"
      | Some rows ->
        Printf.printf "VALUE_ROWS=%d\n" (List.length rows);
        match affine_infer !candidate_budget potential_fuel program terminal initial rows sites with
        | None -> unknown "no checked affine potential within candidate/offset budgets"
        | Some witness ->
          if not (affine_source_count_check source initial rows sites witness) then
            failwith "internal affine check failed";
          (match !progress_fuel with
          | None -> print_endline "RESULT=PrefixCountBound"
          | Some fuel ->
            match progress_infer fuel program terminal rows sites with
            | None -> unknown "no checked progress rank within search budget"
            | Some (ranks,cap) ->
              if not (affine_source_total_check source initial sites
                {affine_total_rows=rows; affine_total_witness=witness;
                 affine_total_ranks=ranks; affine_total_cap=cap})
              then failwith "internal affine count/progress check failed";
              print_endline "RESULT=TerminatingCountBound";
              Printf.printf "PROGRESS_CAP=%s\n" (show cap);
              List.iter (fun (pc,rank) -> Printf.printf "RANK_PC=%s RANK=%s\n" (show pc) (show rank)) ranks);
          print_endline "SCOPE=sequential-assembly-source";
          Printf.printf "COUNT_PCS=%s\nBOUND=%s\n" (String.concat "," (List.map show sites))
            (show witness.affine_witness_upper);
          (match sites with [pc] -> Printf.printf "COUNT_PC=%s\n" (show pc) | _ -> ());
          (match witness.affine_witness_terms with
          | [r,c] when eq_big_int c unit_big_int -> Printf.printf "POTENTIAL_REGISTER=%s\n" (show (register_key r))
          | _ -> ());
          List.iter (fun (r,c) -> Printf.printf "COEFFICIENT_REGISTER=%s COEFFICIENT=%s\n"
            (show (register_key r)) (show c)) witness.affine_witness_terms;
          List.iter (fun (pc,k) -> Printf.printf "OFFSET_PC=%s OFFSET=%s\n" (show pc) (show k)) witness.affine_witness_offsets
  with exn -> unknown (Printexc.to_string exn)
