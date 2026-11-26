(* SPDX-License-Identifier: BSD-3-Clause
   Untrusted, restricted Pastis-style template production. No program recognizer.
   The supplied solver and this module are outside the extracted checker. *)
open Big_int_Z
open Assembly_polynomial
let z = big_int_of_int
let pc a = a.order_value_core.value_pc
let registers = [R0;R1;R2;R3;R4;R5;R6;R7;R8;R9;R10;R11;R12;R13;R14]
module Mono = Map.Make(struct type t = int list let compare = compare end)
let plus = Mono.union (fun _ a b -> Some (add_big_int a b))
let scale c = Mono.map (mult_big_int c)
let rec expand = function
 | PolyConstant c -> Mono.singleton [] c
 | PolyRegister r -> Mono.singleton [int_of_big_int (register_key r)] unit_big_int
 | PolyAdd(a,b) -> plus (expand a) (expand b)
 | PolyMultiply(a,b) -> Mono.fold (fun ma ca out ->
     Mono.fold (fun mb cb out -> plus out (Mono.singleton (List.sort compare (ma@mb))
       (mult_big_int ca cb))) (expand b) out) (expand a) Mono.empty
let coefficient m p = match Mono.find_opt m p with None -> zero_big_int | Some n -> n
let constant n = PolyConstant n
let sum xs = List.fold_left (fun a b -> PolyAdd(a,b)) (constant zero_big_int) xs
let weighted c e = PolyMultiply(constant c,e)
let unique = List.sort_uniq compare_big_int
let bounds rows r =
 let intervals=List.map (fun a -> a.order_value_core.value_registers (register_key r)) rows in
 List.fold_left (fun (l,h) v -> min_big_int l v.interval_lower,max_big_int h v.interval_upper)
   ((List.hd intervals).interval_lower,(List.hd intervals).interval_upper) intervals
let basis degree rows =
 let singles=List.filter_map (fun r -> let l,h=bounds rows r in
   (* Do not spend search space on an unconstrained input register. *)
   if eq_big_int l value_top.interval_lower && eq_big_int h value_top.interval_upper then None
   else Some (PolyAdd(PolyRegister r,constant (minus_big_int l)))) registers in
 let rec pairs = function [] -> [] | x::xs ->
   List.map (fun y -> PolyMultiply(x,y)) xs @ pairs xs in
 constant unit_big_int :: singles @ (if degree=2 then pairs singles else [])

(* solver receives nonnegative integer variables, objective and sparse equality
   rows; it returns coefficients only. Every returned candidate is rechecked. *)
type system = { objective : big_int Stdlib.Array.t;
                equations : (big_int * (int * big_int) list) list }
type outcome = Inferred of polynomial_total_evidence * polynomial_edge_witnesses
             | Unknown of string
exception Unsupported of string
let require = function Some x -> x | None -> raise (Unsupported "unsupported successor or wrapping substitution")
let progress program rows sites =
 let vertices=unique (List.map pc rows) in
 let edges=List.concat_map (fun a -> if List.exists (eq_big_int (pc a)) sites then [] else
   List.map (fun b -> pc a,pc b) (require (order_successors program a)))
   (List.filter (fun a -> program (pc a)<>None) rows) in
 let get ranks p=try List.assoc p ranks with Not_found -> zero_big_int in
 let rec relax fuel ranks =
   let next=List.map (fun p -> p,List.fold_left (fun v (src,dst) ->
     if eq_big_int p src then max_big_int v (succ_big_int (get ranks dst)) else v)
     (get ranks p) edges) vertices in
   if next=ranks then Some next else if fuel=0 then None else relax (fuel-1) next in
 match relax (List.length vertices) (List.map (fun p -> p,zero_big_int) vertices) with
 | None -> None | Some ranks -> Some (ranks,List.fold_left (fun n (_,k)->max_big_int n k) zero_big_int ranks)

let infer ~solve ~max_variables ~max_equations ~total source initial rows sites =
 try
 let code=require (order_load_source source) in
 let program=order_code_image code in
 if not (order_check program (order_source_exit code) initial rows) then
   raise (Unsupported "value evidence failed independent checking");
 let ranks,cap=if total then (match progress program rows sites with Some p->p
   | None -> raise (Unsupported "uncounted control cycle")) else [],zero_big_int in
 let vertices=unique (List.map pc rows) in
 let edges=List.concat_map (fun a -> match program (pc a) with None -> [] | Some ins ->
   List.map (fun b -> pc a,pc b,ins,a) (require (order_successors program a))) rows in
 let keys=List.sort_uniq compare (List.map (fun (p,q,_,_)->p,q) edges) in
 let attempt degree =
   let count=ref 0 in
   let allocate es=List.map (fun e -> let i = !count in incr count; i,e) es in
   let forms=List.map (fun p -> p,allocate (if program p=None then [] else
      basis degree (List.filter (fun a->eq_big_int (pc a) p) rows))) vertices in
   let witnesses=List.map (fun ((p,_) as key) -> key,allocate
     (basis degree (List.filter (fun a->eq_big_int (pc a) p) rows))) keys in
   if !count>max_variables then raise (Unsupported "template variable budget exhausted");
   let equations=List.concat_map (fun (p,q,ins,a) ->
     let terms=List.map (fun (i,e)->i,expand e) (List.assoc p forms) @
       List.map (fun (i,e)->i,scale (z (-1)) (expand (require (polynomial_preexpression a ins e))))
         (List.assoc q forms) @
       List.map (fun (i,e)->i,scale (z (-1)) (expand e)) (List.assoc (p,q) witnesses) in
     let monomials=List.sort_uniq compare ([] :: List.concat_map (fun (_,e)->List.map fst (Mono.bindings e)) terms) in
     List.map (fun m ->
       (if m=[] && List.exists (eq_big_int p) sites then unit_big_int else zero_big_int),
       List.filter_map (fun (i,e)->let c=coefficient m e in if sign_big_int c=0 then None else Some(i,c)) terms)
       monomials) edges in
   if List.length equations>max_equations then raise (Unsupported "template equation budget exhausted");
   let objective=Array.make !count zero_big_int in
   List.iter (fun (i,e)->objective.(i)<-snd (polynomial_bounds e initial.order_value_core.value_registers))
     (List.assoc (pc initial) forms);
   match solve {objective;equations} with
   | None -> None
   | Some coefficients when Array.length coefficients<> !count ||
       Array.exists (fun c->sign_big_int c<0) coefficients -> None
   | Some coefficients ->
     let forms=List.map (fun (p,terms)->p,sum (List.filter_map (fun (i,e)->
       if sign_big_int coefficients.(i)=0 then None else Some(weighted coefficients.(i) e)) terms)) forms in
     let witnesses=List.map (fun (key,terms)->key,List.fold_left (fun w (i,e)->
       if sign_big_int coefficients.(i)=0 then w else RewriteSum(w,
         RewriteScale(coefficients.(i),RewriteInterval e))) (RewriteScale(z 0,RewriteOne)) terms) witnesses in
     let evidence={polynomial_total_rows=rows;polynomial_total_forms=forms;
       polynomial_total_upper=snd (polynomial_bounds (List.assoc (pc initial) forms) initial.order_value_core.value_registers);
       polynomial_total_ranks=ranks;polynomial_total_cap=cap} in
     let check=if total then reflected_source_total_check else reflected_source_count_check in
     if check source initial sites evidence witnesses then Some (evidence,witnesses) else None in
 match attempt 1 with Some(e,w)->Inferred(e,w) | None ->
 (match attempt 2 with Some(e,w)->Inferred(e,w) | None ->Unknown "restricted templates found no checked certificate")
 with Unsupported reason -> Unknown reason

(* Untrusted coverage-reference production; no search occurs in the array checker. *)
let coverage source initial rows =
 let program=order_code_image (require (order_load_source source)) in
 let reference output =
   let rec find i = function []->raise(Unsupported "no covering invariant row")
   | upper::rest -> if order_included output upper then z i else find (i+1) rest in find 0 rows in
 reference initial, List.map(fun a->match program(pc a) with
 | None->[] | Some _->List.map(fun b->Some(reference b)) (require(order_successors program a))) rows
