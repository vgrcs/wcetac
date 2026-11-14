# Assembly traversal and termination examples

From the repository root, run all examples:

```sh
python3 examples/assembly-counts/check.py
```

Expected: `14/14 examples passed`. Add `--verbose` to see the evidence output.
The script requires Python 3 and the root executable; no Rocq, OCaml, GLPK or
Haskell installation is needed to run it. It checks exit codes, result types,
expected bounds where specified, initial alternatives, and failure reasons.
A failure exits with status 1. Each invocation has a 60-second test timeout.

Run one example:

```sh
./wcetac-assembly-order-counts examples/assembly-counts/countdown.s 0 --initial 0 5 5 --termination
```

Here the positional `0` selects instruction address zero to count. The optional
`--initial 0 5 5` restricts register r0 to five. `--termination` additionally
requests termination checking. Expect `BOUND=5` and `TerminatingCountBound`.

With no initial constraints:

```sh
./wcetac-assembly-order-counts examples/assembly-counts/straight-line.s 0,4 --termination
```

`0,4` counts both instructions, which occupy addresses zero and four. Initial PC
is zero. All registers are initially unconstrained Word32 values, both initial
zero flags are checked, and saved ordering outcomes are unknown. The current
binary still requires explicit count sites; counting all sites by default was
suggested but has not been implemented.

The unconstrained straight-line example now returns bound 2: the producer tries
a constant potential before register candidates. The loop examples with explicit
constraints obtain bounds 5, 5, 3 and 10, respectively. In general the producer
accepts its first valid potential rather than minimizing the bound.

`uncounted-cycle.s` deliberately demonstrates two different results: a zero
bound on visits to an unreachable instruction is accepted, while termination
checking returns `Unknown`. `initial-flag-cycle.s` prevents accepting only the
terminating choice of initial zero flag. `Unknown` is not a nontermination
proof. Unsupported instructions and malformed inputs also cannot produce an
accepted result. These are traversal counts, not cycle counts or WCET.

The executable is a native Linux x86-64 build requiring libc, libm and libgmp.
It was copied from the external formal build's `assembly-order-source-runtime`
directory. Its SHA-256 at creation of this example set is:

```text
8b23b9b7fb0eedbeb407e8da601c19559e1aea302bc3428c10db95a1b5a8f165
```

The producer and CLI are untrusted OCaml; acceptance checks use extracted Rocq
code. These executable examples supplement the existing proof and extraction
tests; they are not a substitute for those proofs. To rebuild using the pinned
proof environment and an existing compiled formal build, run
`formal/test_assembly_order_source.py BUILD_DIRECTORY`, then copy the resulting
`BUILD_DIRECTORY/assembly-order-source-runtime/wcetac-assembly-order-counts`
to the repository root. An alternate binary can be tested with
`check.py --executable /path/to/binary`.


Export and independently check a certificate:

```sh
./wcetac-assembly-order-counts examples/assembly-counts/countdown.s 0 --initial 0 5 5 --termination --export /tmp/countdown.cert
./wcetac-assembly-order-verify examples/assembly-counts/countdown.s /tmp/countdown.cert 0 --initial 0 5 5 --termination
```

The verifier must receive the same intended initial restrictions, counted sites
and termination request independently. It does not run analysis or search.
To exercise transport and corrupted-evidence cases against the root binaries:

```sh
python3 formal/test_assembly_order_evidence.py .
```

See `formal/ORDER_EVIDENCE.md` for the format, representation review, and the
remaining trust boundary around text decoding and runtime input handling.


Nested constant-reset loop:

```sh
./wcetac-assembly-order-counts examples/assembly-counts/nested-reset.s 4 --initial 0 3 3 --initial 1 0 0 --initial 2 0 0 --termination --export /tmp/nested.cert
./wcetac-assembly-order-verify examples/assembly-counts/nested-reset.s /tmp/nested.cert 4 --initial 0 3 3 --initial 1 0 0 --initial 2 0 0 --termination
```

Expect bound 15: three outer iterations, each resetting the inner counter to
five. Address 4 counts the inner decrement. r2 is explicitly zero because the
supported assembly subset expresses the reset as `add r1,r2,#5`, not MOV.
r1 initially zero is also an explicit assumption of this example.


The newer location-dependent potential handles an unknown incoming inner counter:

```sh
./wcetac-assembly-order-counts examples/assembly-counts/nested-reset.s 4 --initial 0 3 3 --initial 2 0 0 --location-potential --termination --export /tmp/nested-v2.cert
./wcetac-assembly-order-verify examples/assembly-counts/nested-reset.s /tmp/nested-v2.cert 4 --initial 0 3 3 --initial 2 0 0 --termination
```

Expect bound 15 with no restriction on initial r1. The producer's new flag selects
version-2 potential evidence; the checker dispatches by the certificate version.
Initial assumptions must still be supplied independently to the checker.


Input-dependent inner limit:

```sh
./wcetac-assembly-order-counts examples/assembly-counts/nested-input.s 4 --initial 0 1 3 --initial 2 1 5 --location-potential --termination --export /tmp/input-product.cert
./wcetac-assembly-order-verify examples/assembly-counts/nested-input.s /tmp/input-product.cert 4 --initial 0 1 3 --initial 2 1 5 --termination
```

The inner limit is read from r2, not encoded as a constant instruction operand.
Expect bound 15 for every outer input in [1,3] and inner limit in [1,5]. r1 is
unconstrained initially. The executable checks a numeric bound on that input
box; it does not yet export a symbolic polynomial certificate. See
`formal/PRODUCT_BOUNDS.md` for the separate mechanized symbolic argument.

## Specialized symbolic product checker

From the checkout root:

```sh
./wcetac-assembly-product-bound examples/assembly-counts/nested-input.s 1 3 1 5
python3 examples/assembly-counts/check-product.py
```

This proves termination and bound 15 on visits to address 4 for the recognized
reset-loop source. The exact count for each execution is initial(r0)*initial(r2).
Arguments specify positive signed Word32 ranges for r0 and r2; other registers
and flags are unconstrained. An optional final argument supplies a bound to check.
This specialized theorem-based route does not consume v1/v2 affine certificates
and is not a general polynomial inference procedure. See `formal/PRODUCT_BOUNDS.md`
(from the checkout root) for the proof boundary.

### Automatic polynomial potentials

The additional `wcetac-assembly-polynomial-counts` command computes value
invariants, then searches restricted polynomial potentials and checks the
result with the extracted source checker. For example, from the repository root:

```sh
./wcetac-assembly-polynomial-counts examples/assembly-counts/nested-input.s 4 \
  --initial 0 1 3 --initial 2 1 5 --termination
python3 examples/assembly-counts/check-polynomial.py
```

The first command returns `TerminatingCountBound`, `BOUND=15`, and
`ENTRY_POTENTIAL=r0*r2` for both initial zero flags. Here `4` is the byte address
of the instruction whose visits are counted. `--initial 0 1 3` constrains r0
to [1,3]; `--initial 2 1 5` constrains r2 to [1,5]. Other registers, including
r1, initially admit every Word32 value. Entry PC defaults to zero. No value
iteration-round limit is supplied or used as an execution bound.

Omit `--termination` for prefix counts only. `--zero-flag 0|1` optionally narrows
the initial flag. `--variable-budget N` and `--equation-budget N` bound only
polynomial constraint generation (defaults 4096 and 16384). The optional
`--solver PATH` selects an untrusted Python proposal script; by default the
command uses `formal/runtime/polynomial_template_solver.py` relative to its
installation directory. Python 3 and the GLPK shared library must be available.
The helper searches coefficients 0..2 with a ten-second timeout per attempt.
Failed or unsupported searches return `Unknown`, not a negative bound claim.

This is a separate command so the existing affine command remains available.
The polynomial command currently prints checked results; it does not yet export
exchangeable polynomial evidence files. Rebuild in the pinned environment with
`python3 formal/test_assembly_polynomial.py /tmp/wcetac-loop-build`, then copy
`/tmp/wcetac-loop-build/assembly-polynomial-runtime/wcetac-assembly-polynomial-counts`
to the repository root. Its checker contains neither the solver nor value
fixed-point search; the producer executable links them as separate components.

### Export and independently check polynomial evidence

```sh
./wcetac-assembly-polynomial-counts examples/assembly-counts/nested-input.s 4 \
  --initial 0 1 3 --initial 2 1 5 --termination --export /tmp/nested.poly
./wcetac-assembly-polynomial-verify examples/assembly-counts/nested-input.s \
  /tmp/nested.poly 4 --initial 0 1 3 --initial 2 1 5 --termination
```

The verifier needs the independently selected source, count sites and initial
assumptions. They must match the evidence; a certificate cannot silently narrow
the admitted inputs. Without `--zero-flag`, both flags must be covered. It prints
bound 15 only after every alternative passes the extracted source checker.
It links neither value inference nor polynomial search, Python or GLPK. The
producer's `--solver` option has no counterpart in the verifier.

The versioned text format carries exact integers, interval rows, polynomial
expressions, nonnegative rewrite witnesses and separate progress ranks.
Malformed or false evidence produces `InvalidEvidence`; decoder size-budget
exhaustion produces `Unknown`. The OCaml text codec and command-line input
handling are runtime glue, not an extracted verified parser. Polynomial
normalization still has no claimed linear bound in expression size.

Rebuilding `formal/test_assembly_polynomial.py` also produces
`/tmp/wcetac-loop-build/assembly-polynomial-runtime/wcetac-assembly-polynomial-verify`.
Copy that executable to the repository root alongside the producer.

### Indexed coverage and reference checking

Fresh exports now use polynomial evidence version 2, including explicit
coverage references. The verifier checks those references through the proved
array checker and prints coverage row/edge visit counts. The current indexed
profile supports degree at most two, matching the producer's templates.

Add `--reference` to the verification command to compare with the previous
list-search checker. Version-1 files remain readable and automatically use the
reference route. Higher-degree evidence is available there too; the indexed
profile reports `Unknown` for unsupported degree. The visit statistics measure
coverage only: other table lookups have not yet been converted to arrays, so
this is not a claim of linear complexity for the complete verifier.

Version-2 polynomial replay now also prints `LOOKUP_MODE=dense`. Instructions,
potentials, count sites and progress ranks use checked indexed tables. Rewrite
witnesses use a checked bucket of at most two records per source PC. Ordinary
producer exports satisfy this representation; `--reference` retains the older
list checker. This removes global lookup searches during local checking.
Exact arithmetic and polynomial normalization costs remain separate from the
linear structural traversal claim.
