#!/usr/bin/env python3
"""Extract independent input decoding and check reference results and work bounds."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('proofs', type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix='wcetac-input-work-') as directory:
        out = Path(directory)
        (out/'Extract.v').write_text('''
From Stdlib Require Import ZArith Extraction ExtrOcamlBasic ExtrOcamlNatBigInt
 ExtrOcamlZBigInt ExtrOcamlString ExtrOCamlInt63 ExtrOCamlPArray.
From WcetProof Require Import WireInputWork CfgInputWire MemoryPipelineInputWire LRInputWire.
Extraction Language OCaml.
Extract Constant PrimArray.array "'a" => "'a Parray.t".
Extraction NoInline PrimArray.array.
Extract Constant Z.of_nat => "(fun n -> n)".
Extract Constant Z.to_nat => "(fun z -> Big_int_Z.max_big_int Big_int_Z.zero_big_int z)".
Extraction "flow_work.ml" input_conversion_invocation
 cfg_decode_program_work memory_decode_program_work cfg_decode_model_work memory_decode_model_work
 cfg_lr_decode_model_work memory_lr_decode_model_work cfg_decode_program memory_decode_program
 cfg_decode_model memory_decode_model cfg_lr_decode_model memory_lr_decode_model
 cfg_decode_inputs_measured memory_decode_inputs_measured cfg_lr_decode_inputs_measured memory_lr_decode_inputs_measured
 cfg_decode_inputs memory_decode_inputs cfg_lr_decode_inputs memory_lr_decode_inputs.
''')
        (out/'test.ml').write_text('''
open Flow_work
open Big_int_Z
let z = big_int_of_int
let q n = {qnum=z n;qden=unit_big_int}
let chars s = List.init (String.length s) (String.get s)
let read name = let channel=open_in name in let s=really_input_string channel (in_channel_length channel) in close_in channel;s
let check measured reference rate overhead text =
 let input=chars text in
 let result,work=measured input_conversion_invocation input in
 assert(result=reference input);
 assert(le_big_int work (z(rate*String.length text+overhead)))
let () =
 let root=Sys.argv.(1) in
 let program=read(root^"/cfg/countdown.program") in
 let model=read(root^"/cfg/three.model") in
 let lrmodel=read(root^"/cfg/three.lr.model") in
 let memprogram=read(root^"/memory/store-load.program") in
 let memmodel=read(root^"/memory/cold.model") in
 let memlrmodel=read(root^"/memory/cold.lr.model") in
 let cases text=[text;text^" 42";"";"garbage";"0 1";"57435060 2"] in
 List.iter(check cfg_decode_program_work cfg_decode_program 20 21)(cases program);
 List.iter(check memory_decode_program_work memory_decode_program 20 21)(cases memprogram);
 List.iter(check cfg_decode_model_work cfg_decode_model 14 30)(cases model);
 List.iter(check memory_decode_model_work memory_decode_model 16 45)(cases memmodel);
 List.iter(check cfg_lr_decode_model_work cfg_lr_decode_model 14 32)(cases lrmodel);
 List.iter(check memory_lr_decode_model_work memory_lr_decode_model 16 47)(cases memlrmodel);
 assert(cfg_decode_inputs_measured(chars program)(chars model)=cfg_decode_inputs(chars program)(chars model));
 assert(memory_decode_inputs_measured(chars memprogram)(chars memmodel)=memory_decode_inputs(chars memprogram)(chars memmodel));
 assert(cfg_lr_decode_inputs_measured(chars program)(chars lrmodel)=cfg_lr_decode_inputs(chars program)(chars lrmodel));
 assert(memory_lr_decode_inputs_measured(chars memprogram)(chars memlrmodel)=memory_lr_decode_inputs(chars memprogram)(chars memlrmodel));
 print_endline "Independent inputs: local/LR register/memory records, malformed documents, full consumption and linear byte bounds checked."
''')
        subprocess.run(['rocq','c','-Q',str(args.proofs.resolve()),'WcetProof','Extract.v'],cwd=out,check=True)
        subprocess.run(['ocamlfind','ocamlopt','-thread','-package','zarith,rocq-runtime.kernel',
                        '-linkpkg','flow_work.mli','flow_work.ml','test.ml','-o','test'],cwd=out,check=True)
        subprocess.run([str(out/'test'),str(Path(__file__).resolve().parent/'examples')],cwd=out,check=True)


if __name__ == '__main__':
    main()
