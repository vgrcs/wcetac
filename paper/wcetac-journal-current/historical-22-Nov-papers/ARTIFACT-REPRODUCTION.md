# WCETAC proof and executable-checker reproduction

The source revision used by the manuscript is the provided frozen checkpoint:

`wcetac-single-core-blocking-checkpoint-2026-11-20.zip`
SHA-256: `8a58e117bd8b207ec2d2cfb0259fc9dedb1f4ec0d64261950ca822d0704ab339`

The separately preserved source-level technical manuscript is
`wcetac-service-parameterized-clear-diagrams-2026-11-22.pdf`
SHA-256: `7f66592d11972935fc956920e341097b1aec38ca865fafd16bd9ca18ca787cb4`.

Both files are included in the supporting package. The scientific article
uses their previously validated formal material; the article and the Python
decoder modify **no** proof definitions.

## Requirements

A persistent Linux environment, Python 3, `opam`, a C compiler, GMP
development files and `libglpk` (for producer tests). The complete list of
pinned versions is contained in the checkpoint (`dependencies.lock` and
`system-prerequisites.json`). Network access may be required to fetch the
locked packages.

## Replay source proofs and all checks

Unpack the checkpoint into a fresh directory, then follow its authoritative
`REPRODUCE.txt`. The documented clean bootstrap is:

```sh
unzip wcetac-single-core-blocking-checkpoint-2026-11-20.zip -d checkpoint
cd checkpoint
review_root="$(pwd)"
python3 formal/bootstrap.py \
  --root "$review_root/.review-toolchain/opam" \
  --build-dir "$review_root/.review-toolchain/build" --jobs 4
```

The command installs the isolated toolchain, compiles the formal modules,
replays kernel checks, assumption and dependency audits, and the runtime
tests. The checkpoint's `REPRODUCE.txt` also gives the separate consumer
re-extraction instructions and a 7-case negative/acceptance replay.
The reported successful verification is the archive's frozen audit record;
we have not performed a fresh kernel replay in this article revision.

## Replay extracted source-level consumer

After installing the pinned toolchain, follow step 3 of the checkpoint's
`REPRODUCE.txt`, which compiles `ExtractCfgProducer.v` and
`cfg_source_verify.ml` into `wcetac-cfg-source-verify`. For the archived
local countdown (present in the checkpoint):

```sh
PATH=/nonexistent ./fresh-runtime/wcetac-cfg-source-verify \
    examples/countdown.s examples/local.model examples/local.cert
```

Expected historical output: `PROFILE=cfg-assembly-local-v3`,
`CHECK_RESULT=Accepted`, `ACCEPTED_BOUND=34/1`.

The journal supporting witness provides a separate LR packet and model in
`supplement/countdown-witness/`. With a compatible freshly extracted source
consumer, copy the supplied LR witness into the checkout before checking:

```sh
# From the checkpoint directory, set JOURNAL_DIR to the unpacked article root.
mkdir -p supplement/countdown-witness
cp "$JOURNAL_DIR"/supplement/countdown-witness/{countdown.s,lr.model,lr.cert} supplement/countdown-witness/
PATH=/nonexistent ./fresh-runtime/wcetac-cfg-source-verify --lr \
    supplement/countdown-witness/countdown.s \
    supplement/countdown-witness/lr.model \
    supplement/countdown-witness/lr.cert
```

The archived log (included as `results.json`) records `Accepted` and
`37/1`. The source-bound LR consumer re-run has not been performed here.

## Inspect the certificate fragment

The supplied Python decoder reads the frozen packet in accordance with the
wire-format definitions. Its output is an explanatory witness and does
not validate the certificate: only the extracted source consumer carries
the acceptance theorem.

```sh
cd supplement/countdown-witness
python3 decode_cfg_lr_certificate.py lr.cert complete-decoding.json
```

The archived raw certificate, `DECODED-ENTRY-FRAGMENT.json` and the
work-statistics log preserve the numerical claims used in the paper.

## Trust and publication boundary

Rocq kernel checking concerns the formal definitions and proofs.
Execution of the extracted consumer additionally depends on compiler
versions, runtime libraries, integer/array bindings, and I/O. The RR
proof concerns the formal arbiter transition relation. Hardware-service
refinement and long-term public archival identifiers are separate steps.
This local package has exact byte-level identity but no assigned public DOI.
