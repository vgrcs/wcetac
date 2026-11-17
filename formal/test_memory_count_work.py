#!/usr/bin/env python3
"""Check measured memory count/progress traversal extraction."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-memory-count-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt ExtrOCamlInt63 ExtrOCamlPArray.
From WcetProof Require Import MemoryCountWorkTests MemoryPipelineDiagnostic.
Extraction Language OCaml.
Extract Constant PrimArray.array "'a" => "'a Parray.t".
Extraction NoInline PrimArray.array.
Extraction "count_list.ml" measured_memory_potential measured_memory_progress.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
let z = big_int_of_int
let () =
 let (ok,work) = Count_list.measured_memory_potential (z 2) in
 assert (ok && eq_big_int work (z 17));
 let (_,full_work) = Count_list.measured_memory_potential (z 1) in
 let (ok,_) = Count_list.measured_memory_potential (z 1) in
 assert (not ok && eq_big_int work full_work);
 let (ok,work) = Count_list.measured_memory_progress (z 0) in
 assert (ok && eq_big_int work (z 11));
 let (ok,rejected_work) = Count_list.measured_memory_progress (z (-1)) in
 assert (not ok && eq_big_int rejected_work (z 3));
 print_endline "Memory count/progress extraction passed."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-thread", "-package", "zarith,rocq-runtime.kernel", "-linkpkg",
                        "count_list.mli", "count_list.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
