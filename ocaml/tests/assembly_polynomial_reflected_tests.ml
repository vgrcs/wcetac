(* SPDX-License-Identifier: BSD-3-Clause; independently supplied evidence. *)
open Big_int_Z
open Assembly_polynomial
let z=big_int_of_int
let c n=PolyConstant(z n)
let r n=PolyRegister n
let add a b=PolyAdd(a,b)
let mul a b=PolyMultiply(a,b)
let text s=List.init (String.length s) (String.get s)
let interval l h={interval_lower=z l;interval_upper=z h}
let zero=RewriteScale(z 0,RewriteOne)
let edges xs=List.map (fun (p,q,w)->((z p,z q),w)) xs
let forms xs=List.map (fun (p,e)->(z p,e)) xs
let ranks xs=List.map (fun (p,n)->(z p,z n)) xs
let row pc bindings flag={order_value_core={value_pc=z pc;
 value_registers=List.fold_left (fun regs (rn,l,h)->register_write regs rn (interval l h)) (fun _->value_top) bindings;
 value_zero=flag};order_value_signed=None;order_value_unsigned=None}
let looprow pc l h flag=row pc [R3,l,h;R4,1,1000000] flag
let looprows=[looprow 0 1 1000000 false;looprow 0 1 1000000 true;
 looprow 4 0 999999 false;looprow 4 0 999999 true;looprow 8 0 0 true;looprow 8 1 999999 false;looprow 12 0 0 true]
let product=mul (r R3) (r R4)
let loopforms=forms [0,product;4,product;8,product;12,product]
let remainder=RewriteInterval(add (r R4) (c (-1)))
let loopws=edges [0,4,remainder;4,8,zero;8,0,zero;8,12,zero]
let loopsource=text "loop:;sub r3,r3,#1;cmp r3,#0;bne loop"
let loopevidence={polynomial_total_rows=looprows;polynomial_total_forms=loopforms;
 polynomial_total_upper=big_int_of_string "1000000000000";
 polynomial_total_ranks=ranks[0,0;4,2;8,1;12,0];polynomial_total_cap=z 2}
let nrow pc l0 h0 l1 h1 flag sl ul=
 let a=row pc [R0,l0,h0;R1,l1,h1;R2,1,5] flag in
 {a with order_value_signed=sl;order_value_unsigned=ul}
let known=Some false
let ninitial flag=nrow 0 1 3 (-2147483648) 2147483647 flag None None
let nrows flag=
 let upper=if flag then 2147483647 else 4 in
 [ninitial flag;nrow 4 1 3 1 5 flag None None;nrow 8 1 3 0 4 flag None None;
 nrow 12 1 3 0 0 true known known;nrow 12 1 3 1 upper false known known;
 nrow 16 1 3 0 0 true known known;nrow 4 1 3 1 upper false known known;
 nrow 20 0 2 0 0 true known known;nrow 8 1 3 0 (if flag then 2147483647 else 3) false known known;
 nrow 24 0 0 0 0 true known known;nrow 24 1 2 0 0 false known known;
 nrow 28 0 0 0 0 true known known;nrow 0 1 2 0 0 false known known]
let outside=mul (r R0) (r R2)
let inside=add (mul (add (r R0) (c (-1))) (r R2)) (r R1)
let nforms=forms[0,outside;4,inside;8,inside;12,inside;16,inside;20,outside;24,outside;28,outside]
let nws=edges[0,4,zero;4,8,zero;8,12,zero;12,4,zero;12,16,zero;
 16,20,RewriteInterval(r R1);20,24,zero;24,0,zero;24,28,zero]
let nevidence flag={polynomial_total_rows=nrows flag;polynomial_total_forms=nforms;
 polynomial_total_upper=z 15;polynomial_total_ranks=ranks[0,1;24,2;8,6;20,3;16,4;12,5;4,0;28,0];polynomial_total_cap=z 6}
let nsource=text "outer:;add r1,r2,#0;inner:;sub r1,r1,#1;cmp r1,#0;bgt inner;sub r0,r0,#1;cmp r0,#0;bgt outer"
let checks=ref 0
let expect name expected actual=if expected<>actual then failwith name else (incr checks;Printf.printf "PASS: %s\n" name)
let ()=
 expect "distributive identity" true (polynomial_identity_check outside (add (mul (add (r R0) (c (-1))) (r R2)) (r R2)));
 expect "false identity" false (polynomial_identity_check (r R0) (add (r R0) (c 1)));
 expect "aliases and commutativity" true (polynomial_identity_check (mul (r SL) (r FP)) (mul (r R11) (r R10)));
 let huge=PolyConstant(big_int_of_string "1000000000000000000000000000000") in
 expect "exact large coefficients" true (polynomial_identity_check (add huge huge) (mul (c 2) huge));
 expect "negative cancellation" true (polynomial_identity_check (add (r R1) (mul (c (-1)) (r R1))) (c 0));
 List.iter (fun flag->expect ("countdown "^string_of_bool flag) true
 (reflected_source_total_check loopsource (looprow 0 1 1000000 flag) [z 0] loopevidence loopws)) [false;true];
 List.iter (fun flag->expect ("nested product "^string_of_bool flag) true
 (reflected_source_total_check nsource (ninitial flag) [z 4] (nevidence flag) nws)) [false;true];
 let run e ws=reflected_source_total_check loopsource (looprow 0 1 1000000 false) [z 0] e ws in
 expect "missing branch witness" false (run loopevidence (edges[0,4,remainder;4,8,zero;8,0,zero]));
 expect "incorrect identity witness" false (run loopevidence (edges[0,4,zero;4,8,zero;8,0,zero;8,12,zero]));
 expect "negative witness multiplier" false (run loopevidence (edges[0,4,RewriteScale(z (-1),zero);4,8,zero;8,0,zero;8,12,zero]));
 expect "understated nested bound" false (reflected_source_total_check nsource (ninitial false) [z 4]
 {(nevidence false) with polynomial_total_upper=z 14} nws);
 expect "different source" false (reflected_source_total_check (text "loop:;add r3,r3,#1;cmp r3,#0;bne loop")
 (looprow 0 1 1000000 false) [z 0] loopevidence loopws);
 let no_progress={loopevidence with polynomial_total_ranks=[];polynomial_total_cap=z (-1)} in
 expect "count independent of progress" true (reflected_source_count_check loopsource
 (looprow 0 1 1000000 false) [z 0] no_progress loopws);
 expect "total requires progress" false (run no_progress loopws);
 expect "wraparound substitution forbidden" true (polynomial_preexpression
 (looprow 0 (-2147483648) (-2147483648) false) (OrderBase(LoopSub(R3,R3,z 1))) product=None);
 expect "omitted value invariants" false (run {loopevidence with polynomial_total_rows=[]} loopws);
 expect "cubic identity" true (polynomial_identity_check
 (mul (mul (add (r R0) (c 1)) (r R1)) (r R2))
 (add (mul (mul (r R0) (r R1)) (r R2)) (mul (r R1) (r R2))));
 Printf.printf "%d reflected polynomial extraction checks passed\n" !checks
