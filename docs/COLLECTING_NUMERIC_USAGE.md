# Verified collecting numeric profile

`--profile collecting-numeric` checks typed straight-line numeric programs
against an independently supplied local-memory model. The extracted Rocq
consumer parses all three input files, binds the evidence to the program and
model, and checks invariant coverage, counts, charges and exact LP witnesses.
The Haskell executable only selects this route and invokes the separate
executables. Its existing assembly analysis remains the default `reference`
profile.

The acceptance theorem covers the declared three-slot pipeline, signed interval
registers, cold initialization and instruction-cache collecting semantics. An
uncertain must-cache classification retains both hit and miss successors.
Termination means reaching the end of the typed program with the pipeline
drained. The theorem uses completed logical rounds with a nonnegative bound
on each blocking local-memory service delay. A separate pending-service adapter
derives a departure under an explicit pending-service guarantee; the public
theorem does not yet quantify a separate arrival/wait/departure transition
system. These are local service assumptions; this profile does not instantiate
LR or a multicore controller.

## Build and select the runtime

Use the isolated proof environment described in
[`formal/README.md`](../formal/README.md). From the repository root, with that
environment already provisioned:

```sh
OPAMROOT=/tmp/wcetac-formal-opam opam exec --switch=wcetac -- \
  python3 formal/build.py --build-dir /tmp/wcetac-proof-build
```

The build tests the extracted consumer and generates fresh typed fixtures. To
build and test the standalone runtime again from an already compiled proof
directory, choosing an explicit output location:

```sh
OPAMROOT=/tmp/wcetac-formal-opam opam exec --switch=wcetac -- \
  python3 formal/test_collecting_consumer.py /tmp/wcetac-proof-build \
    --output-dir /tmp/wcetac-collecting-runtime \
    --report /tmp/wcetac-collecting-runtime/report.json

export WCETAC_COLLECTING_KERNEL=/tmp/wcetac-collecting-runtime/wcetac-collecting-checker
export WCETAC_COLLECTING_PRODUCER=/tmp/wcetac-collecting-runtime/wcetac-collecting-producer
```

Without these environment variables, `wcetac` searches `PATH` for
`wcetac-collecting-checker` and `wcetac-collecting-producer`. Runtime artifacts
belong outside the source tree. Build the Haskell executable with the
repository's usual Cabal/native-library configuration.

## Generate and check

The positional argument is the complete typed program path. The collecting
route neither adds `.s` nor reads the assembly benchmark directory.

```sh
wcetac --profile collecting-numeric \
  --model-file /tmp/wcetac-collecting-runtime/dependent.model \
  --certificate /tmp/dependent.cert --flow-budget 2000 \
  /tmp/wcetac-collecting-runtime/dependent.program
```

Generation always invokes the consumer after writing evidence. The producer
can search and propose optimization witnesses; none of its decisions is
trusted by acceptance. Here `--flow-budget` limits the producer's number of
annotations. Exhaustion produces `Unknown` and does not publish a new
certificate.

Independent verification does not invoke the producer:

```sh
wcetac --profile collecting-numeric \
  --model-file /tmp/wcetac-collecting-runtime/dependent.model \
  --verify /tmp/dependent.cert \
  /tmp/wcetac-collecting-runtime/dependent.program
```

The standalone consumer accepts the same three paths:

```sh
"$WCETAC_COLLECTING_KERNEL" \
  /tmp/wcetac-collecting-runtime/dependent.program \
  /tmp/wcetac-collecting-runtime/dependent.model /tmp/dependent.cert
```

Success requires process exit status zero, `PROFILE=collecting-numeric-local-v1`,
`CHECK_RESULT=Accepted`, and an exact `ACCEPTED_BOUND=n/d`. Work counters report
visits to explicit annotations, coverage entries, count obligations, graph
projection and flow edges. `InvalidEvidence` exits unsuccessfully; unsupported
semantics, exhausted budgets, missing runtime/files or runtime resource failures
produce `Unknown`. Neither result supplies a certified WCET.

`--tdm`, `--lr`, `--lr-latency`, `--lr-rate`, `--one-pass`,
`--formal-components` and `--noreduce` belong to the reference route and are
rejected when explicitly supplied with `collecting-numeric`.

## Program and model files

Files contain whitespace-separated decimal integers. No C or assembly compiler
is part of this input path. The typed program header is:

```text
57435050 1 ENTRY_ADDRESS INSTRUCTION_COUNT
FRAME_LENGTH INSTRUCTION_TOKENS...
...
```

Addresses are dense four-byte instruction positions. Entry alignment and the
supported address range are checked. The following complete file starts at
address zero and represents `mov r0, #7` followed by `add r1, r0, #3`:

```text
57435050 1 0 2
4 1 0 1 7
6 0 0 1 0 1 3
```

Instruction frames are defined in
[`NumericInputWire.v`](../formal/theories/NumericInputWire.v). For example, move
has tokens `1 DEST OPERAND`, and a binary operation has
`0 OP DEST LHS OPERAND`. A register operand is `0 REGISTER_TAG`; a constant is
`1 INTEGER`. Binary operation tags are add=0, subtract=1, reverse subtract=2,
multiply=3, and=4, or=5, xor=6, bit-clear=7. Register tags 0–15 identify R0–R15;
aliases retain the existing tags. Source PC uses the immutable occurrence's
address plus four. Numeric destinations may not write PC in this profile.
The exact supported forms are checked by
[`MachineInstructions.v`](../formal/theories/MachineInstructions.v) and
[`MachineProgram.v`](../formal/theories/MachineProgram.v); a recognized parser
constructor alone does not establish support.

The independent model header is:

```text
57435052 1 1 CACHE_CAPACITY DELAY_NUMERATOR DELAY_DENOMINATOR
R0_LO R0_HI ... R15_LO R15_HI
```

The second `1` selects this local-memory profile. Exactly sixteen signed
32-bit intervals are required. Delay denominators must be positive and the
delay must be nonnegative. This complete model declares cache capacity four,
local delay bound 3/2, and initial registers ranging from −10 to 10:

```text
57435052 1 1 4 3 2
-10 10 -10 10 -10 10 -10 10
-10 10 -10 10 -10 10 -10 10
-10 10 -10 10 -10 10 -10 10
-10 10 -10 10 -10 10 -10 10
```

An empty program is `57435050 1 0 0`. It has a separately checked drained
zero-time certificate; it does not require an artificial flow edge.

## Certificate format and proof boundary

Format 3 starts with `57434343 3 1`. Its two initial length-prefixed integer
lists bind the independently supplied program and model. The consumer compares
their decoded integer sequences, so whitespace changes are harmless. Changing
an instruction, model parameter or initial interval requires regenerated
evidence. Equivalent rational numbers with different numerator/denominator
tokens also change this binding.

The remaining fields encode finite annotations, coverage references, edge
references, count graph and witnesses, sparse flow graph and exact primal/dual
witnesses, and the graph projection. The authoritative schema, serializers and
roundtrip proofs are in
[`CollectingCertificateWire.v`](../formal/theories/CollectingCertificateWire.v).
Annotations retain pipeline tasks, captured operands, buffered results, cache
facts and clocks. Consumers derive semantic successors themselves. Old v21 or
component-format-2 evidence is not a format-3 certificate.

The default executable limits each document to 1,048,576 bytes and limits the
explicit structural checking work to 4,000,000. These are resource limits, not
execution-count bounds. Decoder work, domain operations and arithmetic bit
costs are accounted separately; the list-based decoder does not have a claimed
linear-time bound. Certificate generation can grow rapidly because it retains
collecting alternatives and currently emits dense counter evidence.

Assembly parsing, branches and loops, calls and returns, data memory,
clock/occurrence normalization across cycles, and verified LR integration are
outside this profile. The theorem does not verify the entire legacy Haskell
analyzer or compiler. Rocq's kernel, extraction/toolchain and documented exact
integer/array/runtime bindings remain the stated trust boundary. See
[`formal/COLLECTING_PROFILE.md`](../formal/COLLECTING_PROFILE.md) for the current
theorem and outstanding extensions.
