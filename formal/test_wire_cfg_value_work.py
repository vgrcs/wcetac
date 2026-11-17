#!/usr/bin/env python3
"""Check current CFG value-record transport accounting."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-wire-value-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt ExtrOcamlString.
From WcetProof Require Import WireCfgValueWork CfgCertificateWire.
Extraction Language OCaml.
Extraction "count_list.ml" cfg_read_value_work cfg_read_value.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
let z = big_int_of_int
let () =
 List.iter (fun (tokens,expected_work,accepted) ->
   let input = List.map z tokens in
   let (result,work) = Count_list.cfg_read_value_work input in
   assert (result = Count_list.cfg_read_value input);
   assert ((result <> None) = accepted && eq_big_int work (z expected_work)))
   [([0;0;1;-1;0;9],16,true);([0;1;-2;3;1;-1;0;9],23,true);
    ([0;0;2],9,false);([0;0;1;-1;2],15,false)];
 print_endline "CFG value record: intervals, flags, residual input and malformed tags checked."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-package", "zarith", "-linkpkg",
                        "count_list.mli", "count_list.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
