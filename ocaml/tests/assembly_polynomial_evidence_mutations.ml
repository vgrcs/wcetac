(* SPDX-License-Identifier: BSD-3-Clause; test-only semantic evidence corruption. *)
open Assembly_polynomial
module W=Assembly_polynomial_evidence
let ()=
 let e=W.read Sys.argv.(1) in
 let change (f,a,w)=match Sys.argv.(3) with
 | "duplicate-forms"->f,{a with polynomial_total_forms=a.polynomial_total_forms @ [Big_int_Z.zero_big_int,PolyConstant(Big_int_Z.minus_big_int Big_int_Z.unit_big_int)]},w
 | "duplicate-ranks"->f,{a with polynomial_total_ranks=a.polynomial_total_ranks @ [Big_int_Z.zero_big_int,Big_int_Z.minus_big_int Big_int_Z.unit_big_int]},w
 | "table-negative"|"table-outside"|"table-wrap"->
   let pc=Big_int_Z.big_int_of_string (match Sys.argv.(3) with "table-negative"->"-1"|"table-wrap"->"9223372036854775808"|_->"999999") in
   f,{a with polynomial_total_forms=(pc,PolyConstant Big_int_Z.zero_big_int)::a.polynomial_total_forms},w
 | "witness-bucket"->f,a,w@w@w
 | "rows"->f,{a with polynomial_total_rows=[]},w
 | "forms"->f,{a with polynomial_total_forms=[]},w
 | "witnesses"->f,a,[]
 | "ranks"->f,{a with polynomial_total_ranks=[];polynomial_total_cap=Big_int_Z.minus_big_int Big_int_Z.unit_big_int},w
 | "identity"->f,a,List.map(fun(k,_)->k,RewriteOne) w
 | "negative-weight"->f,a,List.map(fun(k,x)->k,RewriteScale(Big_int_Z.minus_big_int Big_int_Z.unit_big_int,x)) w
 | "cubic-zero"->f,{a with polynomial_total_forms=List.map(fun(pc,p)->pc,
   PolyAdd(p,PolyMultiply(PolyConstant Big_int_Z.zero_big_int,
     PolyMultiply(PolyRegister R0,PolyMultiply(PolyRegister R1,PolyRegister R2))))) a.polynomial_total_forms},w
 | "duplicates"->f,{a with polynomial_total_rows=List.concat(List.init 10(fun _->a.polynomial_total_rows))},w
 | "roundtrip"|"alternative"|"legacy"|"coverage-outside"|"coverage-wrap"|"coverage-omit"|"coverage-none"|"coverage-extra"|"entry-outside"->f,a,w
 | _->failwith "unknown mutation" in
 let alternatives=if Sys.argv.(3)="alternative" then [List.hd e.W.alternatives]
 else List.map change e.W.alternatives in
 let coverage=match e.W.coverage with None->None|Some cs->
 if Sys.argv.(3)="legacy" then None else Some(List.map(fun(entry,refs)->
 let modify rs=match Sys.argv.(3),rs with
 | "coverage-outside",_::rest->Some(Big_int_Z.big_int_of_int 999999)::rest
 | "coverage-wrap",_::rest->Some(Big_int_Z.big_int_of_string "9223372036854775808")::rest
 | "coverage-none",_::rest->None::rest
 | "coverage-omit",_::rest->rest
 | "coverage-extra",_->None::rs
 | _->rs in
 (if Sys.argv.(3)="entry-outside" then Big_int_Z.big_int_of_int 999999 else entry),
 (if Sys.argv.(3)="duplicates" then List.concat(List.init 10(fun _->refs)) else List.map modify refs)) cs) in
 W.write Sys.argv.(2) {e with W.alternatives=alternatives;W.coverage=coverage}
