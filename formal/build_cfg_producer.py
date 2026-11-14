#!/usr/bin/env python3
"""Build the untrusted CFG producer and independent extracted consumer.
Run in the pinned opam switch, after compiling required proof modules.
"""
import argparse
from pathlib import Path
import shutil
import subprocess

ROOT=Path(__file__).resolve().parent

def build(proofs, output):
    output.mkdir(parents=True, exist_ok=True)
    shutil.copy2(ROOT/'extraction/ExtractCfgProducer.v',output/'ExtractCfgProducer.v')
    search=(ROOT/'runtime/assembly_order_search.ml').read_text().replace('open Assembly_order_source','open Cfg_producer_kernel',1)
    (output/'cfg_order_search.ml').write_text(search)
    for f in ['cfg_producer.ml','cfg_verify.ml','cfg_glpk.py']:
        shutil.copy2(ROOT/'runtime'/f,output/f)
    subprocess.run(['rocq','c','-Q',str(proofs),'WcetProof','-R',str(proofs/'menhirlib'),'MenhirLib','ExtractCfgProducer.v'],cwd=output,check=True)
    kernel=(output/'cfg_verified.ml').read_text()
    for forbidden in ['order_infer','value_expand','Queue.','Hashtbl.','glpk','potential_infer']:
        if forbidden in kernel: raise RuntimeError('producer leaked into consumer: '+forbidden)
    base=['ocamlfind','ocamlopt','-thread','-package','zarith,rocq-runtime.kernel,unix','-linkpkg']
    subprocess.run(base+['cfg_producer_kernel.mli','cfg_producer_kernel.ml','cfg_order_search.ml','cfg_producer.ml','-o','wcetac-cfg-producer'],cwd=output,check=True)
    subprocess.run(base+['cfg_verified.mli','cfg_verified.ml','cfg_verify.ml','-o','wcetac-cfg-verify'],cwd=output,check=True)
    return output

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('proofs',type=Path);p.add_argument('output',type=Path)
    a=p.parse_args();print(build(a.proofs.resolve(),a.output.resolve()))
