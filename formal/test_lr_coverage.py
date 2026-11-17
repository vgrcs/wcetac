#!/usr/bin/env python3
"""LR value-coverage references are checked; they cannot be replaced by search.

The mutator is untrusted test code using the extracted packet codec. All
semantic annotations, count witnesses and LP witnesses remain unchanged.
Run in the pinned switch after building the producer and LR consumer.
"""
import argparse
from pathlib import Path
import os
import subprocess
import tempfile
from test_cfg_producer import ROOT, run


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('build', type=Path)
    parser.add_argument('checker', type=Path)
    args = parser.parse_args()
    build, checker = args.build.resolve(), args.checker.resolve()
    with tempfile.TemporaryDirectory(prefix='wcetac-lr-coverage-') as directory:
        tmp = Path(directory)
        (tmp/'mutate.ml').write_text('''
open Cfg_producer_kernel
open Big_int_Z
let () =
 let channel=open_in_bin Sys.argv.(1) in
 let text=really_input_string channel (in_channel_length channel) in close_in channel;
 let packet=match fst (cfg_lr_decode_packet_work input_conversion_invocation (List.init (String.length text) (String.get text))) with
 | NumericInputDecoded p -> p | _ -> failwith "test packet did not decode" in
 let cert=packet.cfg_packet_certificate in
 let refs=match Sys.argv.(3) with
 | "missing" -> []
 | "omitted" -> List.map (fun _ -> []) cert.cfg_certificate_value_coverage
 | "invalid" -> List.map (List.map (fun _ -> Some (big_int_of_string "999999999999")))
                     cert.cfg_certificate_value_coverage
 | _ -> failwith "unknown mutation" in
 let changed={packet with cfg_packet_certificate=
   {cert with cfg_certificate_value_coverage=refs}} in
 let output=open_out_bin Sys.argv.(2) in
 output_string output (String.concat " " (List.map string_of_big_int (cfg_lr_packet_tokens changed)));
 close_out output
''')
        subprocess.run(['ocamlfind','ocamlopt','-thread','-package',
                        'zarith,rocq-runtime.kernel,unix','-linkpkg','-I',str(build),
                        str(build/'cfg_producer_kernel.cmx'),'mutate.ml','-o','mutate'],
                       cwd=tmp, check=True)
        source = ROOT/'examples/cfg/countdown.program'
        model = ROOT/'examples/cfg/three.lr.model'
        cert = tmp/'valid.cert'
        run([build/'wcetac-cfg-producer','--lr',source,model,'0',cert,build/'cfg_glpk.py'])
        env = dict(os.environ, PATH='/nonexistent')
        assert 'CHECK_RESULT=Accepted' in run([checker,'cfg',source,model,cert],env=env)
        for mode in ['missing','omitted','invalid']:
            bad = tmp/(mode+'.cert')
            subprocess.run([str(tmp/'mutate'),str(cert),str(bad),mode],check=True)
            result = run([checker,'cfg',source,model,bad],1,env)
            assert 'CHECK_RESULT=InvalidEvidence' in result, result
        print('LR coverage: valid evidence accepted; three reference mutations rejected without optimizer.')


if __name__ == '__main__':
    main()
