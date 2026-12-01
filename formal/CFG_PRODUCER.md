# CFG certificate production

The standalone OCaml producers accept a typed program or supported assembly
source, an independent model, and selected instruction addresses to count.
They compute value/count evidence and collecting cache/pipeline annotations,
construct a timing graph, and use GLPK to propose exact-checkable LP witnesses.
The producer is not trusted by the acceptance theorem.

## Build and run

After the [proof build](README.md), activate the pinned opam environment:

```sh
python3 formal/build_cfg_producer.py /tmp/wcetac-formal-build build/ocaml/cfg
build/ocaml/cfg/wcetac-cfg-producer --assembly \
  formal/examples/cfg/increasing.s formal/examples/cfg/zero.model \
  0 /tmp/increasing.cert build/ocaml/cfg/cfg_glpk.py
PATH=/nonexistent build/ocaml/cfg/wcetac-cfg-source-verify \
  formal/examples/cfg/increasing.s formal/examples/cfg/zero.model \
  /tmp/increasing.cert
```

Producer syntax:

```text
wcetac-cfg-producer [--lr] [--assembly] PROGRAM MODEL COUNT_PCS CERTIFICATE GLPK_BRIDGE
wcetac-memory-producer [--lr] [--assembly] PROGRAM MODEL COUNT_PCS CERTIFICATE GLPK_BRIDGE
```

`COUNT_PCS` is a comma-separated list of architectural instruction addresses
whose visits need bounding (for example `0` or `0,4`). It is not a loop-unfolding
limit. Progress evidence handles uncounted control transitions independently.
The model supplies initial regions and timing parameters; use the corresponding
files in `formal/examples/cfg/` or `formal/examples/memory/`.

With assembly input, check with `wcetac-cfg-source-verify` or
`wcetac-memory-source-verify`. For typed input use `wcetac-cfg-verify` or
`wcetac-memory-verify`. Each takes `PROGRAM MODEL CERTIFICATE`; add `--lr`
consistently for LR service, and optionally `--statistics` to inspect work counts.
For example, the paper's [LR replay](../paper/journal/ARTIFACT-REPRODUCTION.md)
checks the supplied countdown certificate independently of GLPK.

## What the producer calculates

1. Value analysis computes inductive invariants; checked count/potential and
   progress evidence establish traversal bounds and termination obligations.
2. A collecting worklist stabilizes normalized cache/pipeline configurations.
   Traversal bounds do not determine the number of invariant iterations.
3. Timing graph edges are derived from supported machine transfers. Their charges
   account for elapsed work under the chosen service model; they are not fixed
   instruction costs. Counts justify capacities independently.
4. GLPK proposes primal/dual witnesses for the capacitated flow LP. The consumer
   checks rational feasibility, signs and objective agreement exactly.

Numerical conversion and search results are untrusted proposals. Unsupported
operations, exhausted search or failed witness reconstruction return `Unknown`;
they do not authorize a WCET result. Consumer acceptance checks immutable local
invariants and program-derived obligations without convergence search or an
optimizer call. Nonleast inductive annotations are permitted.

## Profiles and guarantees

Register/control and aligned Word32 memory profiles have local-service and
fetch-only LR variants. Data loads/stores retain the current architectural
memory semantics in the LR variants. LR does not introduce an arbiter simulation
inside analysis. The model and certificate must agree; the certificate cannot
choose a different independent model.

See the exact declarations and hypotheses in:

- `CfgAssemblyCheck.v` and `MemoryAssemblyCheck.v`: source/typed acceptance adapters.
- `CfgFiniteCertificate.v`, `MemoryPipelineFinite.v` and `CfgLRFinite.v`:
  finite-maximal execution bounds and no-infinite results for their profiles.
- [Local source soundness](LOCAL_SOURCE_SOUNDNESS.md): operational local-service
  source results and constructive termination.
- [LR resource refinement](LR_RESOURCE_REFINEMENT.md) and
  [RR termination](RR_CONSTRUCTIVE_TERMINATION.md): resource correspondence and
  the operational round-robin instance, with their distinct assumptions.

The runtime and mathematical trust boundaries are described in the
[OCaml guide](../ocaml/README.md). Work counters describe the documented
operation model, not an unconditional native-runtime bound.

## Validation

```sh
python3 formal/test_cfg_source_producer.py build/ocaml/cfg
python3 formal/test_memory_source_producer.py build/ocaml/cfg
python3 formal/validate_cfg_profiles.py /tmp/wcetac-formal-build /tmp/wcetac-profiles
```

The first two commands exercise source-level production and independent
checking. The last re-extracts and tests the exposed profile suite. Passing
runtime tests supplements the proof build; it does not replace kernel checking.
