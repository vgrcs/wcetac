(* SPDX-License-Identifier: BSD-3-Clause. Test-only extraction witnesses. *)
open Numeric_input
let bytes text = List.init (String.length text) (String.get text)
let z = Big_int_Z.big_int_of_string
let zeros = String.concat " " (List.init 16 (fun _ -> "0"))
let model = "57435051 1 4 1 1 1 1 1 1 " ^ zeros
let program = "57435050 1 0 1 4 1 0 1 7"
let decode p m = numeric_decode_inputs (bytes p) (bytes m)
let count = ref 0
let require name test = if not test then failwith name else incr count
let invalid name p m = require name (decode p m = NumericInputInvalid)
let unsupported name p m = require name (decode p m = NumericInputUnsupported)
let () =
  (match decode program model with
  | NumericInputDecoded input ->
    require "source literal" (input.numeric_input_program.machine_program_code = [MachineMove (R0, MachineConstant (z "7"))]);
    require "initial list" (List.length input.numeric_input_initial_words = 16);
    require "independent image" (input.numeric_input_parameters.round_core_model_image (z "0") = None);
    require "rebuilt image" ((machine_program_model input.numeric_input_program input.numeric_input_parameters).round_core_model_image (z "0") = Some (RetirementNumeric (MachineMove (R0, MachineConstant (z "7")))))
  | _ -> failwith "valid inputs rejected");
  invalid "trailing program" (program ^ " 99") model;
  invalid "trailing model" program (model ^ " 99");
  invalid "denominator zero" program ("57435051 1 4 1 0 1 1 1 1 " ^ zeros);
  invalid "negative denominator" program ("57435051 1 4 1 -2 1 1 1 1 " ^ zeros);
  invalid "rate zero" program ("57435051 1 4 1 1 0 1 1 1 " ^ zeros);
  invalid "latency negative" program ("57435051 1 4 -1 1 1 1 1 1 " ^ zeros);
  invalid "negative entry" "57435050 1 -4 0" model;
  invalid "unaligned entry" "57435050 1 2 0" model;
  invalid "overflow exit" "57435050 1 4294967292 0" model;
  invalid "model before unsupported" "57435050 1 0 1 1 99" ("57435051 1 4 1 1 0 1 1 1 " ^ zeros);
  invalid "later malformed" "57435050 1 0 2 1 99 4 1 23 1 7" model;
  invalid "bad integer" "57435050 1 0 1 4 1 0 1 7x" model;
  invalid "oversized declared count" "57435050 1 0 99999999999999999999999999999999999999" model;
  unsupported "unknown version" "57435050 2 0 0" model;
  unsupported "unknown opcode" "57435050 1 0 1 1 99" model;
  unsupported "PC write" "57435050 1 0 1 4 1 21 1 7" model;
  unsupported "multiply immediate" "57435050 1 0 1 6 0 3 0 1 1 7" model;
  let large = "340282366920938463463374607431768211456" in
  let p = "57435050 1 0 1 4 1 22 1 " ^ large in
  let m = "57435051 1 " ^ large ^ " 3 2 2 3 5 7 " ^ zeros in
  (match decode p m with
  | NumericInputDecoded input ->
    require "large alias literal" (input.numeric_input_program.machine_program_code = [MachineMove (SL, MachineConstant (z large))]);
    require "large capacity" (input.numeric_input_parameters.round_core_model_capacity = z large);
    require "exact theta" (input.numeric_input_parameters.round_core_model_theta = {qnum=z "3";qden=z "2"});
    require "exact rho" (input.numeric_input_parameters.round_core_model_rho = {qnum=z "2";qden=z "3"});
    require "exact size" (input.numeric_input_parameters.round_core_model_request_size = {qnum=z "5";qden=z "7"})
  | _ -> failwith "large exact values rejected");
  Printf.printf "numeric input extraction smoke: %d checks passed\n" !count
