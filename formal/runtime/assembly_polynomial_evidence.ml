(* SPDX-License-Identifier: BSD-3-Clause
   Bounded text transport, explicitly outside the extracted proof boundary. *)
open Big_int_Z
open Assembly_polynomial
let z=big_int_of_int
let show=string_of_big_int
exception Budget of string
let reg = function
 | 0->R0|1->R1|2->R2|3->R3|4->R4|5->R5|6->R6|7->R7|8->R8|9->R9
 | 10->R10|11->R11|12->R12|13->R13|14->R14|_->failwith "invalid register"
let interval l h =
 if lt_big_int l value_top.interval_lower || gt_big_int h value_top.interval_upper || gt_big_int l h
 then failwith "invalid interval"; {interval_lower=l;interval_upper=h}
let read_file path =
 let ch=open_in_bin path in Fun.protect ~finally:(fun()->close_in_noerr ch) (fun()->
 let n=in_channel_length ch in if n>33554432 then raise(Budget "file byte budget"); really_input_string ch n)
let hex s=let b=Buffer.create(2*String.length s) in
 String.iter(fun c->Buffer.add_string b (Printf.sprintf "%02x" (Char.code c))) s;Buffer.contents b
let unhex s=if String.length s mod 2<>0 then failwith "invalid hex";
 String.init (String.length s/2) (fun i->Char.chr(int_of_string("0x"^String.sub s (2*i) 2)))
type alternative = bool * polynomial_total_evidence * polynomial_edge_witnesses
type evidence = {source:string;sites:big_int list;initial:(int*big_int*big_int) list;
 total:bool;alternatives:alternative list; coverage:(big_int * big_int option list list) list option}
let write path e =
 let ch=open_out_bin path in Fun.protect ~finally:(fun()->close_out ch) (fun()->
 let token s=output_string ch s;output_char ch '\n' in
 let integer n=token(show n) in let small n=token(string_of_int n) in
 let bool b=small(if b then 1 else 0) in
 let list f xs=small(List.length xs);List.iter f xs in
 let pair (a,b)=integer a;integer b in
 let rec poly = function
 | PolyConstant n->token "C";integer n | PolyRegister r->token "R";integer(register_key r)
 | PolyAdd(a,b)->token "A";poly a;poly b | PolyMultiply(a,b)->token "M";poly a;poly b in
 let rec witness = function
 | RewriteOne->token "O" | RewriteInterval p->token "I";poly p
 | RewriteProduct(a,b)->token "P";witness a;witness b
 | RewriteSum(a,b)->token "S";witness a;witness b
 | RewriteScale(n,w)->token "W";integer n;witness w in
 let flag=function None->small(-1)|Some b->bool b in
 let row a=let c=a.order_value_core in integer c.value_pc;bool c.value_zero;
 flag a.order_value_signed;flag a.order_value_unsigned;
 List.iter(fun i->let v=c.value_registers(z i) in pair(v.interval_lower,v.interval_upper)) (List.init 15 Fun.id) in
 token (if e.coverage=None then "WCETAC-POLYNOMIAL-EVIDENCE-1" else "WCETAC-POLYNOMIAL-EVIDENCE-2");token "word32-ordering-polynomial-v1";
 token("x"^hex e.source);bool e.total;list integer e.sites;
 list(fun(r,l,h)->small r;integer l;integer h) e.initial;
 list(fun(flag,e,ws)->bool flag;list row e.polynomial_total_rows;
 list(fun(p,f)->integer p;poly f) e.polynomial_total_forms;
 token "UPPER";integer e.polynomial_total_upper;
 list pair e.polynomial_total_ranks;integer e.polynomial_total_cap;
 list(fun((p,q),w)->pair(p,q);witness w) ws) e.alternatives;
 (match e.coverage with None->()|Some cs->list(fun(entry,refs)->integer entry;
 list(list(function None->token "N"|Some i->token "J";integer i)) refs) cs))
let read path =
 let tokens=ref(String.split_on_char '\n' (read_file path)) in
 let take()=match !tokens with x::xs->tokens:=xs;x|[]->failwith "truncated evidence" in
 let integer()=let s=take() in
 if String.length s>10000 then raise(Budget "integer size budget");
 let digits=if String.length s>0 && s.[0]='-' then String.sub s 1 (String.length s-1) else s in
 if digits="" || not(String.for_all(fun c->c>='0'&&c<='9') digits) then failwith "invalid integer";
 big_int_of_string s in
 let small()=int_of_big_int(integer()) in
 let bool()=match small() with 0->false|1->true|_->failwith "invalid boolean" in
 let list f=let n=small() in if n<0 then failwith "negative length";
 if n>100000 then raise(Budget "list size budget");List.init n(fun _->f()) in
 let nodes=ref 0 in
 let budget depth=incr nodes;if depth>64 || !nodes>100000 then raise(Budget "expression size budget") in
 let rec poly d=budget d; match take() with
 | "C"->PolyConstant(integer()) | "R"->PolyRegister(reg(small()))
 | "A"->let a=poly(d+1) in let b=poly(d+1) in PolyAdd(a,b)
 | "M"->let a=poly(d+1) in let b=poly(d+1) in PolyMultiply(a,b)
 | _->failwith "invalid polynomial tag" in
 let rec witness d=budget d;match take() with
 | "O"->RewriteOne | "I"->RewriteInterval(poly(d+1))
 | "P"->let a=witness(d+1) in let b=witness(d+1) in RewriteProduct(a,b)
 | "S"->let a=witness(d+1) in let b=witness(d+1) in RewriteSum(a,b)
 | "W"->let n=integer() in let w=witness(d+1) in RewriteScale(n,w)
 | _->failwith "invalid rewrite tag" in
 let pair()=let a=integer() in let b=integer() in a,b in
 let flag()=match small() with -1->None|0->Some false|1->Some true|_->failwith "invalid saved flag" in
 let row()=let pc=integer() in let zero=bool() in let signed=flag() in let unsigned=flag() in
 let rs=Array.init 15(fun _->let l,h=pair() in interval l h) in
 {order_value_core={value_pc=pc;value_zero=zero;value_registers=(fun k->
   if sign_big_int k>=0 && lt_big_int k(z 15) then rs.(int_of_big_int k) else value_top)};
 order_value_signed=signed;order_value_unsigned=unsigned} in
 let indexed=match take() with "WCETAC-POLYNOMIAL-EVIDENCE-1"->false
 | "WCETAC-POLYNOMIAL-EVIDENCE-2"->true|_->failwith "unsupported certificate version" in
 if take()<>"word32-ordering-polynomial-v1" then failwith "wrong model profile";
 let src=take() in if String.length src=0 || src.[0]<>'x' then failwith "invalid source encoding";
 let source=unhex(String.sub src 1 (String.length src-1)) in
 let total=bool() in let sites=list integer in
 let initial=list(fun()->let r=small() in ignore(reg r);let l=integer() in let h=integer() in
 ignore(interval l h);r,l,h) in
 let alternatives=list(fun()->let f=bool() in let rows=list row in
 let forms=list(fun()->let pc=integer() in let e=poly 0 in pc,e) in
 if take()<>"UPPER" then failwith "missing bound";
 let upper=integer() in let ranks=list pair in let cap=integer() in
 let ws=list(fun()->let edge=pair() in let w=witness 0 in edge,w) in
 f,{polynomial_total_rows=rows;polynomial_total_forms=forms;polynomial_total_upper=upper;
 polynomial_total_ranks=ranks;polynomial_total_cap=cap},ws) in
 let coverage=if not indexed then None else Some(list(fun()->
 let entry=integer() in if sign_big_int entry<0 then failwith "negative entry reference";
 let refs=list(fun()->list(fun()->match take() with "N"->None|"J"->let i=integer() in
 if sign_big_int i<0 then failwith "negative coverage reference";Some i
 |_->failwith "invalid coverage tag")) in entry,refs)) in
 if !tokens<>[""] && !tokens<>[] then failwith "trailing evidence";
 {source;sites;initial;total;alternatives;coverage}
