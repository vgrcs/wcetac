# Maintained OCaml runtime sources

This directory contains handwritten producer code, command-line wrappers and
tests. Generated Rocq extraction kernels belong to the selected build directory,
not here. Being located under `formal/` does not make handwritten OCaml verified.

| Role | Maintained sources | Generated dependency |
|---|---|---|
| Register/control evidence production | `cfg_producer.ml`, `cfg_producer_common.ml`, `assembly_order_search.ml` | `cfg_producer_kernel.ml` |
| Aligned Word32 memory evidence production | `memory_producer.ml`, shared CFG helpers | `cfg_producer_kernel.ml` |
| Assembly-source CFG checking CLI | `cfg_source_verify.ml` | `cfg_source_verified.ml` |
| Assembly-source memory checking CLI | `memory_source_verify.ml` | `memory_source_verified.ml` |
| Typed-input checking CLIs | `cfg_verify.ml`, `memory_verify.ml` | `cfg_verified.ml`, `memory_verified.ml` |
| LP witness proposal | `cfg_glpk.py` (Python bridge) | GLPK, on the producer side |
| Standalone value/count tools | `assembly_*driver.ml`, `assembly_*verify.ml`, search/evidence modules | Profile-specific extraction kernels |

The checking wrappers read inputs, invoke extracted diagnostic functions and
print results. The verified acceptance statements concern those checking
functions and their explicit model assumptions; extraction, compiler/runtime
bindings and correct I/O remain part of the executable trust boundary.
Handwritten producer search and GLPK proposals do not need a correctness premise
in the independent certificate-acceptance theorem.

## Build ownership

[`../build_cfg_producer.py`](../build_cfg_producer.py) copies maintained sources
into a requested output directory and invokes
[`../extraction/ExtractCfgProducer.v`](../extraction/ExtractCfgProducer.v).
It creates both producer and independent consumer kernels, then compiles the
separate executables. It also generates `cfg_order_search.ml` from
`assembly_order_search.ml` by adapting its imported extracted module. Edit the
maintained source, not that generated copy.

Within the pinned proof environment, after compiling the required proof modules:

```text
python3 formal/build_cfg_producer.py COMPILED_PROOFS OUTPUT_DIRECTORY
```

The output contains `wcetac-cfg-producer`, `wcetac-memory-producer`,
`wcetac-cfg-source-verify`, `wcetac-memory-source-verify`, and typed checkers.
The builder checks for several prohibited producer/search symbols in generated
consumer kernels. These checks supplement, rather than replace, proof and
extraction validation.

The source checker interfaces are:

```text
wcetac-cfg-source-verify [--statistics] [--lr] SOURCE MODEL CERTIFICATE
wcetac-memory-source-verify [--statistics] [--lr] SOURCE MODEL CERTIFICATE
```

Local service is the default. LR is selected independently of certificate
contents. Unsupported inputs and checking limits do not authorize acceptance.
The statistical output describes its stated operation model, not unconditional
native wall-clock or arithmetic bit complexity.

## Reorganization boundary

The proposed eventual `ocaml/producer`, `ocaml/consumer`, and `ocaml/tests`
layout separates maintained OCaml from `formal/extraction` and `build/extracted`.
No move has occurred yet. Builders, scripts, source packages and evidence
locators must be updated and tested together before changing these paths.
