#!/usr/bin/env python3
"""Extract certificate byte decoding and binding with reference-result and work checks."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('proofs', type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix='wcetac-packet-byte-work-') as directory:
        out = Path(directory)
        (out/'Extract.v').write_text('''
From Stdlib Require Import ZArith Extraction ExtrOcamlBasic ExtrOcamlNatBigInt
 ExtrOcamlZBigInt ExtrOcamlString ExtrOCamlInt63 ExtrOCamlPArray.
From WcetProof Require Import WireWordTailWork WireConsumerPacketWork WireConsumerBindingWork WireInputWork
 CfgBoundWire CfgBoundWireTests MemoryPipelineBoundWire MemoryPipelineFiniteTests LRBoundWire.
Definition memory_fixture := MemoryBoundPacket nil nil memory_finite_empty_certificate.
Extraction Language OCaml.
Extract Constant PrimArray.array "'a" => "'a Parray.t".
Extraction NoInline PrimArray.array.
Extract Constant Z.of_nat => "(fun n -> n)".
Extract Constant Z.to_nat => "(fun z -> Big_int_Z.max_big_int Big_int_Z.zero_big_int z)".
Extraction "flow_work.ml" input_conversion_invocation
 cfg_decode_packet_work cfg_decode_packet memory_decode_packet_work memory_decode_packet
 cfg_lr_decode_packet_work cfg_lr_decode_packet memory_lr_decode_packet_work memory_lr_decode_packet
 cfg_packet_tokens memory_packet_tokens cfg_lr_packet_tokens memory_lr_packet_tokens cfg_bound_fixture memory_fixture
 bind_bytes_work cfg_packet_bound_measured cfg_packet_bound wire_words_tail_work.
''')
        (out/'test.ml').write_text('''
open Flow_work
open Big_int_Z
let z = big_int_of_int
let q n = {qnum=z n;qden=unit_big_int}
let chars s = List.init (String.length s) (String.get s)
let encode tokens = String.concat " " (List.map string_of_big_int tokens)
let check measured reference rate overhead text =
 let input=chars text in
 let result,work=measured input_conversion_invocation input in
 assert(result=reference input);
 assert(le_big_int work (z(rate*String.length text+overhead)))
let () =
 let spaces=List.init 600000(fun _->' ') in
 let words,work=wire_words_tail_work spaces in
 assert(words=[] && eq_big_int work(z 600001));
 let local=encode(cfg_packet_tokens cfg_bound_fixture) in
 let lr=encode(cfg_lr_packet_tokens cfg_bound_fixture) in
 let memory=encode(memory_packet_tokens memory_fixture) in
 let memory_lr=encode(memory_lr_packet_tokens memory_fixture) in
 let cases=[local;lr;memory;memory_lr;local^" 42";"";"garbage";"0 3 2 -2"] in
 List.iter(check cfg_decode_packet_work cfg_decode_packet 292 456) cases;
 List.iter(check cfg_lr_decode_packet_work cfg_lr_decode_packet 292 456) cases;
 List.iter(check memory_decode_packet_work memory_decode_packet 305 463) cases;
 List.iter(check memory_lr_decode_packet_work memory_lr_decode_packet 305 463) cases;
 List.iter(fun (p,m) ->
   assert(cfg_packet_bound_measured(chars p)(chars m)cfg_bound_fixture=cfg_packet_bound(chars p)(chars m)cfg_bound_fixture);
   let _,work=bind_bytes_work input_conversion_invocation(chars p)(chars m)[z 1;z 2][z 3] in
   assert(le_big_int work(z(8*(String.length p+String.length m)+8))))
   [("1 2","3");("1 2","4");("1","3");("bad","3");("1 2","3 bad")];
 print_endline "Certificate bytes: four profiles, wrong profiles, malformed/trailing input, exact binding and byte-work bounds checked."
''')
        subprocess.run(['rocq','c','-Q',str(args.proofs.resolve()),'WcetProof','Extract.v'],cwd=out,check=True)
        subprocess.run(['ocamlfind','ocamlopt','-thread','-package','zarith,rocq-runtime.kernel',
                        '-linkpkg','flow_work.mli','flow_work.ml','test.ml','-o','test'],cwd=out,check=True)
        subprocess.run([str(out/'test'),str(Path(__file__).resolve().parent/'examples')],cwd=out,check=True)


if __name__ == '__main__':
    main()
