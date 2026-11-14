(* SPDX-License-Identifier: BSD-3-Clause
   CLI orchestration is untrusted. Separate value producer and checked potentials. *)
open Big_int_Z
module V = Assembly_polynomial_values
module C = Assembly_polynomial
module P = Assembly_polynomial_search
let z=big_int_of_int
let show=string_of_big_int
let unknown reason=Printf.printf "RESULT=Unknown\nREASON=%s\n" reason;exit 2
let chars s=List.init (String.length s) (String.get s)
let freeze a =
 let regs=Array.init 15 (fun i->a.V.order_value_core.V.value_registers (z i)) in
 {a with V.order_value_core={a.V.order_value_core with V.value_registers=(fun k->
   if sign_big_int k>=0 && lt_big_int k (z 15) then regs.(int_of_big_int k) else V.value_top)}}
let same a b = V.order_value_same a b && List.for_all (fun i ->
 let x=a.V.order_value_core.V.value_registers (z i) and y=b.V.order_value_core.V.value_registers (z i) in
 eq_big_int x.V.interval_lower y.V.interval_lower && eq_big_int x.V.interval_upper y.V.interval_upper)
 (List.init 15 Fun.id)
let rec same_rows xs ys=match xs,ys with
 | [],[]->true | x::xs,y::ys->same x y && same_rows xs ys | _->false
let values code initial =
 let program=V.order_code_image code and terminal=V.order_source_exit code in
 let thresholds=V.order_program_thresholds code in
 let rec loop rows =
   if V.order_check program terminal initial rows then rows else
   let next=List.map freeze (V.order_value_expand thresholds program rows) in
   if same_rows next rows then unknown "stabilized value proposal failed checking" else loop next in
 loop [freeze initial]
(* Explicit field conversion, no unsafe casts. The receiving checker checks the
   full supplied rows anew against its own source and initialization. *)
let convert a =
 let core=a.V.order_value_core in
 {C.order_value_core={C.value_pc=core.V.value_pc; C.value_zero=core.V.value_zero;
 C.value_registers=(fun k->let i=core.V.value_registers k in
   {C.interval_lower=i.V.interval_lower; C.interval_upper=i.V.interval_upper})};
 C.order_value_signed=a.V.order_value_signed; C.order_value_unsigned=a.V.order_value_unsigned}
let polynomial e =
 let terms=P.Mono.bindings (P.expand e) |> List.filter (fun (_,c)->sign_big_int c<>0) in
 if terms=[] then "0" else String.concat " + " (List.map (fun (m,c)->
  let factors=List.map (fun r->"r"^string_of_int r) m in
  String.concat "*" (if eq_big_int c unit_big_int && m<>[] then factors else show c::factors)) terms)
let () = try
 if Array.length Sys.argv<3 then unknown
   "usage: wcetac-assembly-polynomial-counts SOURCE COUNT_PCS [--export FILE] [--termination] [--initial REGISTER LO HI] [--zero-flag 0|1] [--variable-budget N] [--equation-budget N] [--solver PATH]";
 let sites=List.map big_int_of_string (String.split_on_char ',' Sys.argv.(2)) in
 let export=ref None in
 let initials=ref [] and flags=ref [false;true] and total=ref false in
 let variables=ref 4096 and equations=ref 16384 in
 let solver=ref (Filename.concat (Filename.dirname Sys.executable_name) "formal/runtime/polynomial_template_solver.py") in
 let at=ref 3 in
 while !at<Array.length Sys.argv do
   let next n=let i = !at+n in if i>=Array.length Sys.argv then unknown "missing option argument";Sys.argv.(i) in
   (match next 0 with
   | "--export"->export:=Some(next 1);at:= !at+2
   | "--termination"->total:=true;incr at
   | "--solver"->solver:=next 1;at:= !at+2
   | "--zero-flag"->flags:=[(match next 1 with "0"->false|"1"->true|_->unknown "invalid zero flag")];at:= !at+2
   | "--variable-budget"->variables:=int_of_string(next 1);at:= !at+2
   | "--equation-budget"->equations:=int_of_string(next 1);at:= !at+2
   | "--initial"->
     let r=big_int_of_string(next 1) and l=big_int_of_string(next 2) and h=big_int_of_string(next 3) in
     if sign_big_int r<0 || ge_big_int r (z 15) || gt_big_int l h ||
        lt_big_int l V.value_top.V.interval_lower || gt_big_int h V.value_top.V.interval_upper ||
        List.exists (fun (k,_)->eq_big_int k r) !initials then unknown "invalid or repeated initial register";
     initials:=(r,{V.interval_lower=l;V.interval_upper=h}):: !initials;at:= !at+4
   | _->unknown "invalid option")
 done;
 if !variables<0 || !variables>4096 || !equations<0 || !equations>16384 then unknown "invalid template budget";
 let ch=open_in_bin Sys.argv.(1) in
 let source=Fun.protect ~finally:(fun ()->close_in_noerr ch) (fun ()->
   let n=in_channel_length ch in if n>1048576 then unknown "source byte budget exceeded";
   chars(really_input_string ch n)) in
 let code=match V.order_load_source source with Some c->c|None->unknown "unsupported or malformed source" in
 if not(List.for_all (fun p->List.exists (fun (q,_)->eq_big_int p q) code) sites) then unknown "count site is not an instruction";
 let results=List.map (fun flag ->
   let initial={V.order_value_core={V.value_pc=z 0;V.value_zero=flag;V.value_registers=(fun k->
     match List.find_opt(fun (r,_)->eq_big_int k r) !initials with Some(_,i)->i|None->V.value_top)};
     V.order_value_signed=None;V.order_value_unsigned=None} in
   let rows=List.map convert (values code initial) in
   match P.infer ~solve:(Assembly_polynomial_solver.solve !solver) ~max_variables:!variables
     ~max_equations:!equations ~total:!total source (convert initial) rows sites with
   | P.Unknown why->unknown why
   | P.Inferred(e,w)->
     let check=if !total then C.reflected_source_total_check else C.reflected_source_count_check in
     if not(check source (convert initial) sites e w) then unknown "independent final check failed";
     flag,e,w) !flags in
 (match !export with None->()|Some path->Assembly_polynomial_evidence.write path
   {source=String.of_seq(List.to_seq source);sites;initial=List.sort compare
     (List.map(fun(r,i)->int_of_big_int r,i.V.interval_lower,i.V.interval_upper) !initials);
    total= !total;alternatives=results;coverage=Some(List.map(fun(flag,e,_)->
      let initial={C.order_value_core={C.value_pc=z 0;C.value_zero=flag;C.value_registers=(fun k->
        match List.find_opt(fun(r,_)->eq_big_int r k) !initials with None->C.value_top
        | Some(_,i)->{C.interval_lower=i.V.interval_lower;C.interval_upper=i.V.interval_upper})};
        C.order_value_signed=None;C.order_value_unsigned=None} in
      P.coverage source initial e.C.polynomial_total_rows) results)});
 let bound=List.fold_left(fun n (_,e,_)->max_big_int n e.C.polynomial_total_upper) (z 0) results in
 Printf.printf "RESULT=%s\nSCOPE=polynomial-assembly-source\nBOUND=%s\nINITIAL_ALTERNATIVES=%d\nVALUE_ROWS=%d\n"
   (if !total then "TerminatingCountBound" else "PrefixCountBound") (show bound) (List.length results)
   (List.fold_left(fun n (_,e,_)->n+List.length e.C.polynomial_total_rows) 0 results);
 Printf.printf "COUNT_PCS=%s\n" (String.concat "," (List.map show sites));
 Printf.printf "INITIAL_REGISTERS=%s\n" (if !initials=[] then "all-Word32-values" else "explicit-intervals;others-all-Word32-values");
 List.iter(fun (flag,e,_)->Printf.printf "INITIAL_ZERO_FLAG=%d\nENTRY_POTENTIAL=%s\n"
   (if flag then 1 else 0) (polynomial (List.assoc (z 0) e.C.polynomial_total_forms))) results
 with exn->unknown(Printexc.to_string exn)
