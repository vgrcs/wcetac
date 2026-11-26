(* SPDX-License-Identifier: BSD-3-Clause *)
open Big_int_Z
open Assembly_polynomial
open Assembly_polynomial_search
open Assembly_polynomial_reflected_tests
let solver system = Assembly_polynomial_solver.solve Sys.argv.(1) system
let infer ?(solve=solver) ?(budget=4096) source initial rows sites =
 Assembly_polynomial_search.infer ~solve ~max_variables:budget ~max_equations:16384 ~total:true source initial rows sites
let accepted label expected = function
 | Unknown reason -> failwith(label^": "^reason)
 | Inferred(e,w) ->
   if not(eq_big_int e.polynomial_total_upper (z expected)) then
     failwith(label^": unexpected bound "^string_of_big_int e.polynomial_total_upper);
   Printf.printf "PASS: inferred %s bound %d\n" label expected; e,w
let unknown label = function Unknown _ -> Printf.printf "PASS: %s\n" label | _->failwith label
let rec has_product = function
 | PolyMultiply(PolyAdd(PolyRegister _,_),PolyAdd(PolyRegister _,_))->true
 | PolyMultiply(a,b)|PolyAdd(a,b)->has_product a || has_product b | _->false
let () =
 List.iter (fun flag ->
   let e,_=accepted ("nested "^string_of_bool flag) 15 (infer nsource (ninitial flag) (nrows flag) [z 4]) in
   if not(List.exists (fun (_,p)->has_product p) e.polynomial_total_forms) then failwith "expected inferred product";
   if not(polynomial_identity_check (List.assoc (z 0) e.polynomial_total_forms) outside) then failwith "expected symbolic entry product") [false;true];
 ignore(accepted "countdown" 1000000 (infer loopsource (looprow 0 1 1000000 false) looprows [z 0]));
 unknown "budget exhaustion" (infer ~budget:0 nsource (ninitial false) (nrows false) [z 4]);
 unknown "invalid value evidence" (infer nsource (ninitial false) [] [z 4]);
 unknown "solver failure" (infer ~solve:(fun _->None) nsource (ninitial false) (nrows false) [z 4]);
 unknown "forged zero proposal" (infer ~solve:(fun s->Some(Array.make (Array.length s.objective) (z 0)))
   nsource (ninitial false) (nrows false) [z 4]);
 let rename_row a =
   let old=a.order_value_core.value_registers in
   {a with order_value_core={a.order_value_core with value_registers=(fun k ->
     if eq_big_int k (z 7) then old (z 0) else
     if eq_big_int k (z 8) then old (z 1) else
     if eq_big_int k (z 9) then old (z 2) else value_top)}} in
 let renamed=text "again:;add r8,r9,#0;repeat:;sub r8,r8,#1;cmp r8,#0;bgt repeat;sub r7,r7,#1;cmp r7,#0;bgt again" in
 ignore(accepted "renamed registers and labels" 15
   (infer renamed (rename_row (ninitial false)) (List.map rename_row (nrows false)) [z 4]));
 unknown "uncounted cycle cannot prove termination"
   (infer nsource (ninitial false) (nrows false) []);
 let badrows=List.map (fun a -> {a with order_value_core={a.order_value_core with value_pc=z 99}}) looprows in
 unknown "wrong program-point evidence" (infer loopsource (looprow 0 1 1000000 false) badrows [z 0]);
 unknown "negative solver proposal" (infer ~solve:(fun s->Some(Array.make (Array.length s.objective) (z (-1))))
   nsource (ninitial false) (nrows false) [z 4]);
 Printf.printf "11 polynomial inference checks passed\n"
