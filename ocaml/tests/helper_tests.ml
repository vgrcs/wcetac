(* SPDX-License-Identifier: BSD-3-Clause *)
(* Test-only instantiations of exported helpers. These examples are not an
   admitted machine model and never authorize a WCET result. *)
let z = Big_int_Z.big_int_of_int
let q n d = { Kernel.qnum = z n; Kernel.qden = z d }
let checks = ref 0
let expect name value =
  incr checks;
  if not value then failwith name

let ops = {
  Kernel.initial_annotation = (fun () -> z 0);
  Kernel.annotation_admitted = (fun _ -> true);
  Kernel.annotation_included = Big_int_Z.le_big_int;
  Kernel.derived_successors = (fun () upper -> Some [Some upper; None]);
}

let invariant interface entry annotations references =
  Kernel.check_invariant_indexed_with_work interface () entry annotations references

let input arrival previous size = {
  Kernel.lr_arrival_upper = arrival;
  Kernel.lr_previous_upper = previous;
  Kernel.lr_size_upper = size;
}

let () =
  let accepted = invariant ops (z 0) [z 7; z 9]
      [[Some (z 0); None]; [Some (z 1); None]] in
  expect "nonleast invariant" accepted.Kernel.invariant_check_result;
  expect "one annotation visit" (Big_int_Z.eq_big_int
    accepted.Kernel.invariant_annotation_visits (z 2));
  expect "one coverage visit" (Big_int_Z.eq_big_int
    accepted.Kernel.invariant_coverage_visits (z 4));
  expect "missing transition" (not (invariant ops (z 0) [z 7]
    [[Some (z 0)]]).Kernel.invariant_check_result);
  expect "invented feasible transition" (not (invariant ops (z 0) [z 7]
    [[Some (z 0); Some (z 0)]]).Kernel.invariant_check_result);
  let huge = Big_int_Z.big_int_of_string "340282366920938463463374607431768211456" in
  expect "huge entry cannot wrap" (not (invariant ops huge [z 7]
    [[Some (z 0); None]]).Kernel.invariant_check_result);
  expect "huge reference cannot wrap" (not (invariant ops (z 0) [z 7]
    [[Some huge; None]]).Kernel.invariant_check_result);
  expect "omitted row" (not (invariant ops (z 0) [z 7; z 9]
    [[Some (z 0); None]]).Kernel.invariant_check_result);
  let increasing = { ops with Kernel.derived_successors =
      (fun () upper -> Some [Some (Big_int_Z.succ_big_int upper); None]) } in
  expect "insufficient invariant" (not (invariant increasing (z 0) [z 7]
    [[Some (z 0); None]]).Kernel.invariant_check_result);
  let fractional = input (q 2 1) (q 3 1) (q 1 1) in
  expect "fractional LR bound"
    (Kernel.check_lr_obligation (q 1 3) (q 2 3) fractional (q 9 2));
  expect "nonleast LR bound"
    (Kernel.check_lr_obligation (q 1 3) (q 2 3) fractional (q 20 1));
  expect "understated LR bound"
    (not (Kernel.check_lr_obligation (q 1 3) (q 2 3) fractional (q 4 1)));
  expect "retained previous envelope"
    (not (Kernel.check_lr_obligation (q 1 1) (q 1 1)
      (input (q 0 1) (q 10 1) (q 1 1)) (q 2 1)));
  expect "negative relative clocks"
    (Kernel.check_lr_obligation (q 0 1) (q 1 1)
      (input (q (-5) 1) (q (-3) 1) (q 1 1)) (q (-2) 1));
  expect "common clock shift"
    (Kernel.check_lr_obligation (q 0 1) (q 1 1)
      (input (q 2 1) (q 4 1) (q 1 1)) (q 5 1));
  let valid, visits = Kernel.check_lr_evidence_with_work (q 1 3) (q 2 3)
      [fractional; fractional] [q 9 2; q 10 1] in
  expect "LR table acceptance" valid;
  expect "one LR row visit" (Big_int_Z.eq_big_int visits (z 2));
  expect "missing LR output" (not (fst
    (Kernel.check_lr_evidence_with_work (q 1 3) (q 2 3)
      [fractional; fractional] [q 9 2])));
  expect "extra LR output" (not (fst
    (Kernel.check_lr_evidence_with_work (q 1 3) (q 2 3)
      [fractional] [q 9 2; q 10 1])));
  expect "empty obligations still validate model" (not (fst
    (Kernel.check_lr_evidence_with_work (q (-1) 1) (q 1 1) [] [])));
  Printf.printf "%d extracted helper checks passed\n" !checks
