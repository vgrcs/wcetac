# Rocq development

This directory contains the machine semantics, abstract operations, invariant,
count, timing and optimization proofs, together with extraction and tests.
Maintained OCaml sources live in [../ocaml/](../ocaml/README.md).

## Build

Requirements include Python 3, opam, a C compiler and GMP development files.
Producer tests also require GLPK. The pinned dependencies are in
[dependencies.lock](dependencies.lock): Rocq 9.1.1, Stdlib 9.0.0,
MathComp 2.6.0 and OCaml 4.14.2, with the recorded supporting packages.

Install into an isolated opam root and build:

```sh
python3 formal/bootstrap.py --root /tmp/wcetac-formal-opam \
  --build-dir /tmp/wcetac-formal-build --jobs 4
```

Network access is needed to fetch missing packages. The bootstrap refuses the
user's global opam root. With that environment already installed:

```sh
opam exec --root=/tmp/wcetac-formal-opam --switch=wcetac -- \
  python3 formal/build.py --build-dir /tmp/wcetac-formal-build
```

`build.py` compiles the development, runs kernel/assumption and dependency
checks, and exercises extraction according to its declared validation stages.
Its output records source identities and results; an old log is not validation
of a changed checkout. To run subsequent commands in the same environment:

```sh
eval "$(opam env --root=/tmp/wcetac-formal-opam --switch=wcetac --set-switch)"
python3 formal/build_cfg_producer.py /tmp/wcetac-formal-build build/ocaml/cfg
python3 formal/validate_cfg_profiles.py /tmp/wcetac-formal-build /tmp/wcetac-profiles
```

See the [OCaml guide](../ocaml/README.md) for executable arguments. The full
profile-validation runner needs GLPK for producer tests; independent consumers
do not invoke it. Generated files belong in build directories, not source folders.

## Proof interfaces and scope

- [Local source soundness](LOCAL_SOURCE_SOUNDNESS.md): acceptance, finite-maximal
  timing bounds and termination for the declared local machine profile.
- [LR resource refinement](LR_RESOURCE_REFINEMENT.md) and
  [constructive LR termination](LR_CONSTRUCTIVE_TERMINATION.md): the connection
  between resource executions, machine-generated requests and CFG evidence.
- [Constructive round-robin termination](RR_CONSTRUCTIVE_TERMINATION.md): the
  operational resource instance and its configuration hypotheses.
- [CFG producer](CFG_PRODUCER.md) and [transition contract](CFG_TRANSITION_CONTRACT.md):
  invariant generation, timing graphs and supported instruction semantics.
- [Interval adjunction](INTERVAL_ADJUNCTION.md) and
  [cache/pipeline domains](CACHE_PIPELINE_DOMAINS.md): domain interpretation.
- [Order evidence](ORDER_EVIDENCE.md) and [product bounds](PRODUCT_BOUNDS.md):
  value/count evidence, separate from timing analysis.

The theorem declarations in `theories/` determine the exact supported scope.
Technical notes may retain checkpoint-specific descriptions. Local service,
generic LR service and operational RR have distinct premises. These results do
not establish physical-hardware refinement or equality with exact concrete WCET.

## Source organization and trust

- `theories/`, `tests/`: definitions, proofs and regression witnesses.
- `extraction/`: generated-kernel interfaces.
- `grammar/`, `vendor/`: frontend and reused library sources.
- `examples/`: independently supplied programs and model inputs.
- `assumptions.json`, `proof_layers.json`: allowed logical assumptions and
  checked dependency boundaries.
- `reuse.json`, `notices/`, `LICENSE`: reuse provenance and licensing.

Producer search and GLPK proposals remain untrusted. The consumer checks supplied
evidence; it does not repeat invariant convergence or optimization. Kernel proof
checking and extracted program execution have different trust boundaries:
OCaml compilation, runtime/numerical bindings and correct I/O remain relevant.
