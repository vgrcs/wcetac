(* SPDX-License-Identifier: BSD-3-Clause
   Checker-only process: links no widening, solver, or candidate generator.
   Transport and independent-input handling are explicit runtime assumptions. *)
open Assembly_order_source_checker
open Big_int_Z
module Wire = Assembly_order_evidence
let z=big_int_of_int
let number=big_int_of_string
let show=string_of_big_int
let top={interval_lower=number "-2147483648";interval_upper=number "2147483647"}
let reg i=match i with 0->R0|1->R1|2->R2|3->R3|4->R4|5->R5|6->R6|7->R7|8->R8|9->R9|10->R10|11->R11|12->R12|13->R13|14->R14|_->failwith "invalid register"
let interval l h=let l=number l and h=number h in
  if lt_big_int l top.interval_lower || gt_big_int h top.interval_upper || gt_big_int l h then failwith "invalid interval";
  {interval_lower=l;interval_upper=h}
let flag = function -1->None|0->Some false|1->Some true|_->failwith "invalid saved flag"
let row (r:Wire.row)=
  if List.length r.registers<>15 then failwith "wrong register vector length";
  let registers=Array.of_list (List.map (fun (l,h)->interval l h) r.registers) in
  {order_value_core={value_pc=number r.pc;value_zero=r.zero;value_registers=(fun k ->
    if sign_big_int k>=0 && lt_big_int k (z 15) then registers.(int_of_big_int k) else top)};
   order_value_signed=flag r.signed;order_value_unsigned=flag r.unsigned}
let ()=try
  if Array.length Sys.argv<4 then failwith "usage: wcetac-assembly-order-verify SOURCE EVIDENCE COUNT_PCS [--initial REG LO HI] [--zero-flag 0|1] [--termination]";
  let source=Wire.read_file Sys.argv.(1) in let evidence=Wire.read Sys.argv.(2) in
  let sites=List.map number (String.split_on_char ',' Sys.argv.(3)) in
  let initial=ref [] and flags=ref [false;true] and total=ref false and next=ref 4 in
  while !next<Array.length Sys.argv do
    match Sys.argv.(!next) with
    | "--termination" -> total:=true;incr next
    | "--zero-flag" when !next+1<Array.length Sys.argv ->
      flags:=[(match Sys.argv.(!next+1) with "0"->false|"1"->true|_->failwith "invalid initial flag")];next:= !next+2
    | "--initial" when !next+3<Array.length Sys.argv ->
      let r=int_of_string Sys.argv.(!next+1) in ignore(reg r);
      if List.exists (fun (k,_,_)->r=k) !initial then failwith "duplicate initial register";
      let v=interval Sys.argv.(!next+2) Sys.argv.(!next+3) in
      initial:=(r,show v.interval_lower,show v.interval_upper):: !initial;next:= !next+4
    | _ -> failwith "invalid option"
  done;
  if evidence.source<>source then failwith "program bytes differ";
  if evidence.sites<>List.map show sites || evidence.initial<>List.sort compare !initial || evidence.total<> !total then failwith "independent assumptions differ";
  if List.map (fun (a:Wire.alternative)->a.flag) evidence.alternatives<> !flags then failwith "missing or unexpected initial alternative";
  let text=List.init (String.length source) (String.get source) in
  let pair (a,b)=number a,number b in
  let bound=List.fold_left (fun bound (a:Wire.alternative) ->
    let init={order_value_core={value_pc=zero_big_int;value_zero=a.flag;
      value_registers=(fun k -> match List.find_opt (fun (r,_,_)->eq_big_int (z r) k) !initial with
        None->top | Some (_,l,h)->interval l h)};order_value_signed=None;order_value_unsigned=None} in
    let rows=List.map row a.rows in
    let w={affine_witness_terms=List.map (fun (r,c)->reg r,number c) a.terms;
      affine_witness_offsets=List.map pair a.offsets;affine_witness_upper=number a.upper} in
    let valid=match a.forms with
    | None -> if !total then order_source_total_check text init sites
      {order_total_rows=rows;order_total_witness=w;order_total_ranks=List.map pair a.ranks;order_total_cap=number a.cap}
      else order_source_count_check text init sites {order_count_rows=rows;order_count_witness=w}
    | Some fs ->
      if a.terms<>[] then failwith "unexpected global coefficients in version 2";
      let lw={location_witness_forms=List.map (fun (p,ts)->number p,List.map (fun (r,c)->reg r,number c) ts) fs;
        location_witness_offsets=w.affine_witness_offsets;location_witness_upper=w.affine_witness_upper} in
      if !total then location_source_total_check text init sites
        {location_total_rows=rows;location_total_witness=lw;location_total_ranks=List.map pair a.ranks;location_total_cap=number a.cap}
      else location_source_count_check text init sites {location_count_rows=rows;location_count_witness=lw} in
    if not valid then failwith "semantic evidence check failed";
    max_big_int bound w.affine_witness_upper) zero_big_int evidence.alternatives in
  Printf.printf "RESULT=%s\nBOUND=%s\nINITIAL_ALTERNATIVES=%d\n"
    (if !total then "TerminatingCountBound" else "PrefixCountBound") (show bound) (List.length evidence.alternatives)
with exn -> Printf.printf "RESULT=InvalidEvidence\nREASON=%s\n" (Printexc.to_string exn);exit 2
