(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Immutable typed fixture mutations only. All semantic successor, inclusion,
   terminal, charge, count and LP decisions are made by the extracted kernel.
   The frozen fixtures were generated at proof-build time. No producer search,
   optimizer or machine-int conversion runs in this checking harness. *)
open Collecting

let z = Big_int_Z.big_int_of_string
let q numerator denominator = { qnum = z numerator; qden = z denominator }
let nat value = Big_int_Z.big_int_of_int value
let equal_z = Big_int_Z.eq_big_int
let checks = ref 0
let require name test = if not test then failwith name else incr checks
let replace index value entries = List.mapi (fun position old -> if position = index then value else old) entries
let program = collecting_test_finite_program
let parameters = collecting_test_finite_parameters
let registers = collecting_test_finite_registers
let certificate = collecting_test_finite_certificate
let check evidence = collecting_check_finite program parameters registers evidence
let accepts name evidence =
  match check evidence with
  | CollectingAccepted bound -> require name (equal_z bound.qnum (z "6") && equal_z bound.qden (z "1"))
  | _ -> failwith name
let invalid name evidence = require name (check evidence = CollectingInvalidEvidence)
let change_clock index clock evidence =
  { evidence with collecting_finite_annotations = List.mapi
      (fun position (core, previous) -> (core, if position = index then clock else previous))
      evidence.collecting_finite_annotations }

let () =
  accepts "complete numeric certificate" certificate;
  accepts "exact fractional dual" collecting_test_finite_fractional_certificate;
  require "frozen annotation count" (List.length certificate.collecting_finite_annotations = 10);
  require "both first fetch outcomes" (List.hd certificate.collecting_finite_coverage = [Some (nat 1); Some (nat 2)]);
  let interpreted = collecting_finite_certificate_meaning certificate in
  let work = check_invariant_with_work
    (collecting_invariant_operations program parameters registers) ()
    interpreted.collecting_certificate_invariants in
  require "invariant accepted" work.invariant_check_result;
  require "one visit per annotation" (equal_z work.invariant_annotation_visits (nat 10));
  require "one visit per successor reference" (equal_z work.invariant_coverage_visits (nat 9));
  invalid "missing coverage row"
    {certificate with collecting_finite_coverage = List.tl certificate.collecting_finite_coverage};
  invalid "missing edge row"
    {certificate with collecting_finite_edges = List.tl certificate.collecting_finite_edges};
  invalid "omitted cache branch"
    {certificate with collecting_finite_coverage = replace 0 [Some (nat 1)] certificate.collecting_finite_coverage};
  invalid "false infeasibility"
    {certificate with collecting_finite_coverage = replace 0 [None; Some (nat 2)] certificate.collecting_finite_coverage};
  invalid "wrong cache case"
    {certificate with collecting_finite_coverage = replace 0 [Some (nat 2); Some (nat 2)] certificate.collecting_finite_coverage};
  invalid "coverage reference outside table"
    {certificate with collecting_finite_coverage = replace 0 [Some (nat 999); Some (nat 2)] certificate.collecting_finite_coverage};
  let huge = z "340282366920938463463374607431768211456" in
  invalid "arbitrary precision entry does not wrap"
    {certificate with collecting_finite_entry = huge};
  invalid "arbitrary precision coverage does not wrap"
    {certificate with collecting_finite_coverage = replace 0 [Some huge; Some (nat 2)] certificate.collecting_finite_coverage};
  invalid "omitted semantic edge"
    {certificate with collecting_finite_edges = replace 0 [nat 0] certificate.collecting_finite_edges};
  invalid "wrong semantic edge binding"
    {certificate with collecting_finite_edges = replace 0 [nat 1; nat 0] certificate.collecting_finite_edges};
  invalid "false live-pipeline terminal"
    {certificate with
      collecting_finite_coverage = replace 1 [] certificate.collecting_finite_coverage;
      collecting_finite_edges = replace 1 [] certificate.collecting_finite_edges};
  invalid "understated successor clock" (change_clock 1 (q "0" "1") certificate);
  let undercharged = collecting_test_finite_undercharged_certificate in
  require "undercharged LP algebra is valid"
    (check_flow undercharged.collecting_finite_flow_graph undercharged.collecting_finite_flow_witness);
  invalid "semantic timing rejects valid undercharged LP" undercharged;
  let cw = certificate.collecting_finite_count_witness in
  invalid "unjustified capacity"
    {certificate with collecting_finite_count_witness =
      {cw with count_upper = replace 1 (z "0") cw.count_upper}};
  let fw = certificate.collecting_finite_flow_witness in
  invalid "wrong LP claim"
    {certificate with collecting_finite_flow_witness = {fw with flow_claimed = q "5" "1"}};
  invalid "sub-floating-point exact disagreement"
    {certificate with collecting_finite_flow_witness = {fw with flow_claimed =
      q "60000000000000000000000000000000000001" "10000000000000000000000000000000000000"}};
  invalid "negative dual multiplier"
    {certificate with collecting_finite_flow_witness =
      {fw with flow_lower = replace 0 (q "-1" "1") fw.flow_lower}};
  invalid "duplicate LP column"
    {certificate with collecting_finite_flow_witness =
      {fw with flow_columns = replace 1 (nat 0) fw.flow_columns}};
  require "independent program mismatch"
    (collecting_check_finite
      {program with machine_program_code = [MachineMove (R0, MachineConstant (z "9"))]}
      parameters registers certificate = CollectingInvalidEvidence);
  require "independent local-delay mismatch"
    (collecting_check_finite program {parameters with local_machine_delay = q "3" "1"}
      registers certificate = CollectingInvalidEvidence);
  require "negative local delay unsupported"
    (collecting_check_finite program {parameters with local_machine_delay = q "-1" "1"}
      registers certificate = CollectingUnknown);
  require "unsupported PC destination"
    (collecting_check_finite
      {program with machine_program_code = [MachineMove (R15, MachineConstant (z "7"))]}
      parameters registers certificate = CollectingUnknown);
  require "invalid independent register shape"
    (collecting_check_finite program parameters (List.tl registers) certificate = CollectingUnknown);
  Printf.printf "collecting numeric consumer extraction: %d checks passed; accepted bound 6; 10 annotation visits, 9 successor references\n" !checks
