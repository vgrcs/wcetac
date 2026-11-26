#!/usr/bin/env python3
"""Build the independent extracted memory CFG consumer in the pinned switch."""
from runtime_paths import runtime_source
import argparse
from pathlib import Path
import shutil
import subprocess
ROOT = Path(__file__).resolve().parent

def build(proofs, output):
    output.mkdir(parents=True, exist_ok=True)
    shutil.copy2(ROOT / 'extraction/ExtractMemoryConsumer.v', output)
    shutil.copy2(runtime_source('memory_verify.ml'), output)
    subprocess.run(['rocq', 'c', '-Q', str(proofs), 'WcetProof',
                    'ExtractMemoryConsumer.v'], cwd=output, check=True)
    kernel = (output / 'memory_verified.ml').read_text()
    for forbidden in ['order_infer', 'value_expand', 'Queue.', 'Hashtbl.',
                      'glpk', 'potential_infer', 'cold_certificate']:
        if forbidden in kernel:
            raise RuntimeError('producer leaked into consumer: ' + forbidden)
    subprocess.run(['ocamlfind', 'ocamlopt', '-thread', '-package',
                    'zarith,rocq-runtime.kernel', '-linkpkg',
                    'memory_verified.mli', 'memory_verified.ml', 'memory_verify.ml',
                    '-o', 'wcetac-memory-verify'], cwd=output, check=True)
    return output

if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('proofs', type=Path)
    parser.add_argument('output', type=Path)
    args = parser.parse_args()
    print(build(args.proofs.resolve(), args.output.resolve()))
