#!/usr/bin/env python3
"""Check LP witness record parsing and structural work."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-wire-flow-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt ExtrOcamlString.
From WcetProof Require Import WireFlowWork CollectingCertificateWire.
Extraction Language OCaml.
Extraction "count_list.ml" read_flow_witness_work collecting_read_flow_witness read_flow_graph_work collecting_read_flow_graph.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
let z = big_int_of_int
let () =
 List.iter (fun (tokens,expected_work,accepted) ->
   let input = List.map z tokens in
   let (result,work) = Count_list.read_flow_witness_work input in
   assert (result = Count_list.collecting_read_flow_witness input);
   assert ((result <> None) = accepted && eq_big_int work (z expected_work)))
   [([0;0;0;0;0;1;2;9],25,true);
    ([0;0;0;0;0;1;0],24,false);
    ([-1],3,false);([0;0],10,false);
    ([1;0;1;1;2;1;0;1;1;0;1;1;1;2;1;2],49,true)];
 List.iter (fun (tokens,expected_work,accepted) ->
   let input = List.map z tokens in
   let (result,work) = Count_list.read_flow_graph_work input in
   assert (result = Count_list.collecting_read_flow_graph input);
   assert ((result <> None) = accepted && eq_big_int work (z expected_work)))
   [([2;0;1;1;0;1;3;5;9],27,true);([2;0;1;0],14,true);
    ([-1],3,false);([2;0;1;1;0],19,false)];
 print_endline "LP graph and witness records: fractional values, malformed lengths and denominators checked."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-package", "zarith", "-linkpkg",
                        "count_list.mli", "count_list.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
