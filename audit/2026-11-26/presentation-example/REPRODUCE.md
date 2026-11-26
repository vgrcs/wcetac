# Reproduction and evidence status

The fresh example used current untrusted producer sources and the existing
extracted producer kernel under `.proof-toolchain/blocking-final-runtime`.
The producer and inspection helper were freshly compiled, but proofs were not
re-extracted or re-kernel-checked on 26 November. The independent consumer was
the previously built `wcetac-cfg-source-verify` from that same runtime directory.
Its source and extracted kernel are supplied in runtime/ for inspection/build.
The prior audit's fresh source matching/kernel checks remain dated 25 November.

From the included `audit/2026-11-26/presentation-example/runtime/` directory,
with the pinned OCaml/Rocq runtime packages installed:

```sh
ocamlfind ocamlopt -thread -package zarith,rocq-runtime.kernel,unix -linkpkg cfg_producer_kernel.mli cfg_producer_kernel.ml cfg_order_search.ml cfg_producer_common.ml cfg_producer.ml -o wcetac-cfg-producer
ocamlfind ocamlopt -thread -package zarith,rocq-runtime.kernel,unix -linkpkg cfg_source_verified.mli cfg_source_verified.ml cfg_source_verify.ml -o wcetac-cfg-source-verify
ocamlfind ocamlopt -thread -package zarith,rocq-runtime.kernel,unix -linkpkg cfg_producer_kernel.cmx cfg_producer_common.cmx inspect.ml -o inspect
./wcetac-cfg-producer --assembly --lr ../example/countdown.s ../example/lr.model 0 ../example/fresh.cert cfg_glpk.py
PATH=/nonexistent ./wcetac-cfg-source-verify --lr --statistics ../example/countdown.s ../example/lr.model ../example/fresh.cert
./inspect ../example/countdown.s ../example/lr.model ../example/fresh.cert
```

GLPK shared library and Python are required by production; the checker does
not require them. A different optimizer version may choose different optimal
witnesses. The recorded exact packet is independently replayable regardless.

`decode_cfg_lr_certificate.py` independently decodes the packet for display.
`explain_data.py` round-trips its encoding, checks exact LP arithmetic, records
the selected path and invokes six negative replay cases. Its checker path is
recorded relative to the original workspace and may need changing on another
machine. Inspection/plot/encoding Python scripts are untrusted review helpers;
only the extracted independent checker authorizes acceptance.

`make_figures.py` creates DOT, SVG and PDF with Graphviz. `render_pdf.py` renders
Markdown narrative into the supplied TeX/PDF with pdflatex. Read the supplied
Markdown/JSON if these optional presentation tools are unavailable.

Fresh results: 125 annotations, 128 edges; Accepted 34/1; six InvalidEvidence
mutations; 128 recomputed inclusion checks true; exact primal=dual=34.
The logical chain's historical kernel provenance is in the included closure
audit. No full release/build regression run was performed for this example.
