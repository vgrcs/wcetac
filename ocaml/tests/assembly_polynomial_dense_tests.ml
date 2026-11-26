(* SPDX-License-Identifier: BSD-3-Clause; runtime refinement witnesses. *)
open Big_int_Z
open Assembly_polynomial
let z=big_int_of_int
let checks=ref 0
let check name b=if not b then failwith name else (incr checks; Printf.printf "PASS: %s\n" name)
let ()=
 let bindings=[z 0,z 7;z 4,z 12;z 0,z 99] in
 let table=match dense_build (z 9) (fun v _->v) (z 0) bindings with Some t->t|None->failwith "table" in
 check "dense first duplicate wins" (eq_big_int (dense_get (z 0) table (z 0)) (z 7));
 check "dense initialized slot" (eq_big_int (dense_get (z 0) table (z 4)) (z 12));
 check "dense absent slot" (eq_big_int (dense_get (z 0) table (z 3)) (z 0));
 check "dense negative read" (eq_big_int (dense_get (z 0) table (z (-1))) (z 0));
 check "dense one past end" (eq_big_int (dense_get (z 0) table (z 9)) (z 0));
 check "dense huge read cannot wrap" (eq_big_int (dense_get (z 0) table (big_int_of_string "9223372036854775808")) (z 0));
 check "dense negative write rejected" (dense_build (z 9) (fun v _->v) (z 0) [z (-1),z 1]=None);
 check "dense one past write rejected" (dense_build (z 9) (fun v _->v) (z 0) [z 9,z 1]=None);
 check "dense huge write cannot wrap" (dense_build (z 9) (fun v _->v) (z 0) [big_int_of_string "9223372036854775808",z 1]=None);
 let code=[z 0,OrderBase(LoopSub(R0,R0,z 1))] in
 let ws=[(z 0,z 4),RewriteOne;(z 0,z 0),RewriteScale(z 0,RewriteOne)] in
 let t=match build_polynomial_tables code [z 0] [z 0,PolyConstant(z 7);z 0,PolyConstant(z 99)] [z 0,z 2;z 0,z 99] ws with Some t->t|None->failwith "tables" in
 check "dense polynomial and rank first wins" (tables_form t (z 0)=PolyConstant(z 7) && eq_big_int (tables_rank t (z 0)) (z 2));
 check "dense witnesses retain target identity" (tables_witness t (z 0) (z 4)=Some RewriteOne && tables_witness t (z 0) (z 2)=None);
 check "dense oversized witness bucket rejected" (build_polynomial_tables code [] [] [] (ws@ws)=None);
 Printf.printf "%d dense lookup extraction checks passed\n" !checks
