(* SPDX-License-Identifier: BSD-3-Clause
   Links only extracted checking and text transport, never inference or a solver. *)
open Big_int_Z
open Assembly_polynomial
module W=Assembly_polynomial_evidence
exception Unsupported of string
let z=big_int_of_int
let show=string_of_big_int
let ()=try
 if Array.length Sys.argv<4 then failwith "usage: wcetac-assembly-polynomial-verify SOURCE EVIDENCE COUNT_PCS [--initial REG LO HI] [--zero-flag 0|1] [--termination]";
 let source=W.read_file Sys.argv.(1) in let evidence=W.read Sys.argv.(2) in
 let sites=List.map big_int_of_string (String.split_on_char ',' Sys.argv.(3)) in
 let reference=ref false in
 let visits=ref(z 0) and edges=ref(z 0) in
 let initial=ref [] and flags=ref [false;true] and total=ref false and at=ref 4 in
 while !at<Array.length Sys.argv do
   let next n=if !at+n>=Array.length Sys.argv then failwith "missing option argument" else Sys.argv.(!at+n) in
   match next 0 with
   | "--reference"->reference:=true;incr at
   | "--termination"->total:=true;incr at
   | "--zero-flag"->flags:=[(match next 1 with "0"->false|"1"->true|_->failwith "invalid initial flag")];at:= !at+2
   | "--initial"->let r=int_of_string(next 1) in ignore(W.reg r);
     let l=big_int_of_string(next 2) and h=big_int_of_string(next 3) in ignore(W.interval l h);
     if List.exists(fun(k,_,_)->k=r) !initial then failwith "duplicate initial register";
     initial:=(r,l,h):: !initial;at:= !at+4
   | _->failwith "invalid option"
 done;
 if evidence.W.source<>source then failwith "program bytes differ";
 if evidence.W.sites<>sites || evidence.W.initial<>List.sort compare !initial || evidence.W.total<> !total
 then failwith "independent assumptions differ";
 if List.map(fun(f,_,_)->f) evidence.W.alternatives<> !flags then failwith "missing or unexpected initial alternative";
 let text=List.init(String.length source)(String.get source) in
 let code=match order_load_source text with Some c->c|None->failwith "unsupported source" in
 let program_table=match dense_build (add_big_int (mult_big_int (z 4) (z (List.length code))) (z 1))
   (fun ins _->Some ins) None code with Some t->t|None->failwith "invalid program table" in
 if not(List.for_all(fun p->dense_get None program_table p<>None) sites) then failwith "invalid count site";
 let covered=match evidence.W.coverage with
 | None->List.map(fun a->a,None) evidence.W.alternatives
 | Some cs->if List.length cs<>List.length evidence.W.alternatives then failwith "coverage alternative mismatch";
   List.map2(fun a c->a,Some c) evidence.W.alternatives cs in
 let upper=List.fold_left(fun bound ((flag,e,ws),coverage)->
   let init={order_value_core={value_pc=z 0;value_zero=flag;value_registers=(fun k->
     match List.find_opt(fun(r,_,_)->eq_big_int k(z r)) !initial with
     | None->value_top|Some(_,l,h)->W.interval l h)};order_value_signed=None;order_value_unsigned=None} in
   let check=if !total then reflected_source_total_check else reflected_source_count_check in
   let valid=match coverage with
   | Some(entry,refs) when not !reference ->
     if not(polynomial_quadratic e.polynomial_total_forms ws) then raise(Unsupported "indexed profile requires degree at most two");
     let result=polynomial_dense_source !total text init sites e ws entry refs in
     visits:=add_big_int !visits result.polynomial_indexed_rows;
     edges:=add_big_int !edges result.polynomial_indexed_edges;
     result.polynomial_indexed_accepted
   | _ -> check text init sites e ws in
   if not valid then failwith "semantic evidence check failed";
   max_big_int bound e.polynomial_total_upper) (z 0) covered in
 Printf.printf "RESULT=%s\nSCOPE=polynomial-assembly-source\nBOUND=%s\nINITIAL_ALTERNATIVES=%d\n"
   (if !total then "TerminatingCountBound" else "PrefixCountBound") (show upper) (List.length !flags);
 Printf.printf "LOOKUP_MODE=%s\nCOVERAGE_MODE=%s\nCOVERAGE_ROW_VISITS=%s\nCOVERAGE_EDGE_VISITS=%s\n"
  (if evidence.W.coverage<>None && not !reference then "dense" else "reference")
  (if evidence.W.coverage<>None && not !reference then "indexed" else "reference") (show !visits) (show !edges)
 with
 | Unsupported why | W.Budget why->Printf.printf "RESULT=Unknown\nREASON=%s\n" why;exit 2
 | exn->Printf.printf "RESULT=InvalidEvidence\nREASON=%s\n" (Printexc.to_string exn);exit 2
