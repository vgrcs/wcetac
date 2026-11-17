#!/usr/bin/env python3
"""Check pipeline core-record transport accounting."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-wire-core-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt ExtrOcamlString.
From WcetProof Require Import WirePipelineCoreWork CollectingCertificateWire.
Extraction Language OCaml.
Extraction "count_list.ml" read_core_work collecting_read_core.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
let z = big_int_of_int
let () =
 List.iter (fun (tokens,expected_work,accepted) ->
   let input = List.map z tokens in
   let (result,work) = Count_list.read_core_work input in
   assert (result = Count_list.collecting_read_core input);
   assert ((result <> None) = accepted && eq_big_int work (z expected_work)))
   [([0;0;0;1;0;0;0;0;9],26,true);
    ([0;0;2;0;4;8;1;0;0;0;1;0;0;0;0;9],49,true);
    ([0;0;3],9,false)];
 print_endline "Pipeline core record: active/reusable slots, residual input and invalid tags checked."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-package", "zarith", "-linkpkg",
                        "count_list.mli", "count_list.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
