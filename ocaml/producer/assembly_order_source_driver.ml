(* SPDX-License-Identifier: BSD-3-Clause
   Untrusted proposal driver; all successful results pass the extracted
   source-facing affine checker. Value stabilization and constraint solving are separate. *)
open Assembly_order_source
open Big_int_Z
let unknown reason = Printf.printf "RESULT=Unknown\nREASON=%s\n" reason; exit 2
let number = big_int_of_string
let show = string_of_big_int
let z = big_int_of_int
let valid_interval index lo hi =
  sign_big_int index >= 0 && lt_big_int index (z 15) &&
  ge_big_int lo value_top.interval_lower && le_big_int hi value_top.interval_upper && le_big_int lo hi
let () =
  if Array.length Sys.argv < 3 then begin
    prerr_endline "usage: wcetac-assembly-order-counts SOURCE COUNT_PCS [--location-potential] [--export FILE] [--termination] [--zero-flag 0|1] [--candidate-budget N] [--initial REGISTER LO HI]";
    exit 2
  end;
  try
    let location = ref false in
    let export = ref None in
    let initial_intervals = ref [] in
    let flags = ref [false;true] in
    let sites = List.map number (String.split_on_char ',' Sys.argv.(2)) in
    let termination = ref false and candidate_budget = ref affine_default_budget in
    let next = ref 3 in
    while !next < Array.length Sys.argv do
      match Sys.argv.(!next) with
      | "--location-potential" -> location:=true; incr next
      | "--export" when !next+1 < Array.length Sys.argv -> export := Some Sys.argv.(!next+1); next := !next+2
      | "--zero-flag" when !next+1 < Array.length Sys.argv ->
          flags := [ (match Sys.argv.(!next+1) with "0" -> false | "1" -> true | _ -> unknown "invalid zero flag") ];
          next := !next+2
      | "--termination" -> termination := true; incr next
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
    if sign_big_int !candidate_budget < 0 then unknown "invalid candidate budget";
    let channel = open_in_bin Sys.argv.(1) in
    let source = Fun.protect ~finally:(fun () -> close_in_noerr channel) (fun () ->
      let n = in_channel_length channel in
      if n > 1048576 then unknown "source exceeds byte budget";
      let text = really_input_string channel n in List.init n (String.get text)) in
    match order_load_source source with
    | None -> unknown "source is malformed or outside supported subset"
    | Some code ->
      if not (List.for_all (fun site -> List.exists (fun (pc,_) -> eq_big_int pc site) code) sites) then
        unknown "count site is not an instruction";
      let program = order_code_image code in
      let terminal = mult_int_big_int 4 (z (List.length code)) in
      let results = List.map (fun flag ->
      let initial_core = {value_pc=zero_big_int; value_zero=flag; value_registers=(fun k ->
        match List.find_opt (fun (r,_) -> eq_big_int r k) !initial_intervals with
        | Some (_,range) -> range | None -> value_top)} in
      let initial = {order_value_core=initial_core; order_value_signed=None; order_value_unsigned=None} in
      match Assembly_order_search.values (order_program_thresholds code) program terminal initial with
      | None -> unknown "stabilized value proposal fails invariant checking"
      | Some rows ->

        let proposed = if !location then
          Option.map (fun w -> ({affine_witness_terms=[];affine_witness_offsets=w.location_witness_offsets;
            affine_witness_upper=w.location_witness_upper},Some w.location_witness_forms))
            (Assembly_order_search.location_potential program terminal initial rows sites !candidate_budget)
          else Option.map (fun w -> w,None) (Assembly_order_search.potential program terminal initial rows sites !candidate_budget) in
        match proposed with
        | None -> unknown "no checked affine potential in searched coefficient family"
        | Some (witness,forms) ->
          let lw forms={location_witness_forms=forms;location_witness_offsets=witness.affine_witness_offsets;location_witness_upper=witness.affine_witness_upper} in
          let count_ok=match forms with None -> order_source_count_check source initial sites
            {order_count_rows=rows;order_count_witness=witness}
            | Some f -> location_source_count_check source initial sites {location_count_rows=rows;location_count_witness=lw f} in
          if not count_ok then failwith "internal affine check failed";
          let ranks = if not !termination then None else
            match Assembly_order_search.progress program terminal rows sites with
            | None -> unknown "no checked progress rank: uncounted abstract cycle or unsupported successor"
            | Some (ranks,cap) ->
              let total_ok=match forms with None -> order_source_total_check source initial sites
                {order_total_rows=rows;order_total_witness=witness;order_total_ranks=ranks;order_total_cap=cap}
                | Some f -> location_source_total_check source initial sites
                  {location_total_rows=rows;location_total_witness=lw f;location_total_ranks=ranks;location_total_cap=cap} in
              if not total_ok then failwith "internal ordering termination check failed";
              Some (ranks,cap) in
          flag,rows,witness,ranks,forms) !flags in
      (match !export with None -> () | Some path ->
        let open Assembly_order_evidence in
        let option = function None -> -1 | Some false -> 0 | Some true -> 1 in
        let pair (a,b)=show a,show b in
        let alternatives=List.map (fun (flag,rows,w,ranks,forms) ->
          let rows=List.map (fun a -> {pc=show a.order_value_core.value_pc;zero=a.order_value_core.value_zero;
            signed=option a.order_value_signed;unsigned=option a.order_value_unsigned;
            registers=List.init 15 (fun i -> let r=a.order_value_core.value_registers (z i) in show r.interval_lower,show r.interval_upper)}) rows in
          let ranks,cap=match ranks with None -> [],zero_big_int | Some x -> x in
          {flag;rows;forms=Option.map (List.map (fun (p,ts)->show p,List.map (fun (r,c)->int_of_big_int (register_key r),show c) ts)) forms;terms=List.map (fun (r,c)->int_of_big_int (register_key r),show c) w.affine_witness_terms;
           offsets=List.map pair w.affine_witness_offsets;upper=show w.affine_witness_upper;
           ranks=List.map pair ranks;cap=show cap}) results in
        write path {source=String.of_seq (List.to_seq source);sites=List.map show sites;
          initial=List.sort compare (List.map (fun (r,v)->int_of_big_int r,show v.interval_lower,show v.interval_upper) !initial_intervals);
          total= !termination;alternatives});
      (* Publish success only after every initial alternative has been checked.
         The maximum covers the union, not merely one chosen initial flag. *)
      let upper=List.fold_left (fun bound (_,_,w,_,_) ->
        max_big_int bound w.affine_witness_upper) zero_big_int results in
      Printf.printf "RESULT=%s\nSCOPE=ordering-assembly-source\nBOUND=%s\nCOUNT_PCS=%s\nINITIAL_ALTERNATIVES=%d\n"
        (if !termination then "TerminatingCountBound" else "PrefixCountBound")
        (show upper) (String.concat "," (List.map show sites)) (List.length results);
      Printf.printf "INITIAL_REGISTERS=%s\n"
        (if !initial_intervals=[] then "all-Word32-values" else "explicit-intervals;others-all-Word32-values");
      Printf.printf "VALUE_ROWS=%d\n" (List.fold_left (fun n (_,rows,_,_,_) -> n+List.length rows) 0 results);
      List.iter (fun (flag,_,w,ranks,forms) ->
        Printf.printf "INITIAL_ZERO_FLAG=%d\n" (if flag then 1 else 0);
        (match forms with None -> () | Some fs -> List.iter (fun (p,ts) ->
          List.iter (fun (r,c) -> Printf.printf "FORM_PC=%s REGISTER=%s COEFFICIENT=%s\n" (show p) (show (register_key r)) (show c)) ts) fs);
        List.iter (fun (r,c) -> Printf.printf "COEFFICIENT_REGISTER=%s COEFFICIENT=%s\n"
          (show (register_key r)) (show c)) w.affine_witness_terms;
        List.iter (fun (pc,k) -> Printf.printf "OFFSET_PC=%s OFFSET=%s\n" (show pc) (show k)) w.affine_witness_offsets;
        match ranks with None -> () | Some (ranks,cap) ->
          Printf.printf "PROGRESS_CAP=%s\n" (show cap);
          List.iter (fun (pc,rank) -> Printf.printf "RANK_PC=%s RANK=%s\n" (show pc) (show rank)) ranks
      ) results
  with exn -> unknown (Printexc.to_string exn)
