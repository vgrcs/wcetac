#!/usr/bin/env python3
"""Extract and execute memory values, collecting rounds and CFG invariant checking."""
from runtime_paths import runtime_source
from pathlib import Path
import argparse
import shutil
import subprocess
import tempfile
ROOT=Path(__file__).resolve().parent
p=argparse.ArgumentParser(description=__doc__);p.add_argument('proofs',type=Path);a=p.parse_args()
with tempfile.TemporaryDirectory(prefix='wcetac-memory-values-') as temporary:
    work=Path(temporary)
    shutil.copy2(ROOT/'extraction/ExtractMemoryValueTests.v',work/'ExtractMemoryValueTests.v')
    shutil.copy2(runtime_source('memory_value_tests.ml'),work/'driver.ml')
    subprocess.run(['rocq','c','-Q',str(a.proofs.resolve()),'WcetProof','ExtractMemoryValueTests.v'],cwd=work,check=True)
    subprocess.run(['ocamlfind','ocamlopt','-thread','-package','zarith,rocq-runtime.kernel','-linkpkg','memory_value_tests.mli','memory_value_tests.ml','driver.ml','-o','memory-tests'],cwd=work,check=True)
    subprocess.run([str(work/'memory-tests')],check=True)
