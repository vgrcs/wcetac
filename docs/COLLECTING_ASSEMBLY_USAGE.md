# Verified assembly input for the collecting numeric model

The explicit `collecting-assembly` profile accepts a restricted assembly source
file. Its extracted consumer lexes, parses and loads that file itself before
running the existing invariant, count, timing and exact LP checks. The main
theorem is
`CollectingAssemblyConsumer.collecting_assembly_bytes_accepted_sound`.
The Haskell adapter supplies file paths and reports the kernel's decision.

This profile uses the same straight-line numeric machine, cold initial cache,
interval registers, three pipeline slots and bounded local-memory delay as
[the typed numeric profile](../formal/COLLECTING_PROFILE.md). It adds a verified
source frontend; it does not add branches, calls, data accesses or LR service.
Acceptance bounds every maximal execution of the declared completed-round
semantics, excludes infinite round sequences and establishes a drained execution
from every admitted initial state. The separate pending-service interpretation
and the numerical/runtime assumptions remain as documented for that model.

## Build and run

The isolated formal build checks the pinned Menhir 20260209 library and
regenerates the parser. Its extraction tests build two separate executables in
the build directory's `assembly-runtime` subdirectory:

```sh
export WCETAC_ASSEMBLY_KERNEL=/tmp/wcetac-formal-assembly-build/assembly-runtime/wcetac-assembly-checker
export WCETAC_ASSEMBLY_PRODUCER=/tmp/wcetac-formal-assembly-build/assembly-runtime/wcetac-assembly-producer

wcetac --profile collecting-assembly --model-file local.model \
  --certificate program.cert program.s
wcetac --profile collecting-assembly --model-file local.model \
  --verify program.cert program.s
```

The producer is untrusted and may exhaust its annotation budget. Generation
invokes the separate consumer before reporting verified acceptance. Verification
does not invoke a producer, optimizer, convergence search or loop unfolding.
The typed numeric profile and the default v21 reference route remain available.

## Supported source

For example:

```asm
.text
.align 2
.global main
.type main, %function
main:
mov r0, #1
add r1, r0, #2
mov r2, r1, lsl #1
```

The declared language has lowercase numeric mnemonics `add`, `sub`, `rsb`,
`mul`, `and`, `orr`, `eor`, `bic`, `mov`, `mvn` and `smull`, restricted to the
operand forms admitted by the existing machine. Shifted moves support the
existing immediate/register shift subset. Decoded forms excluded by machine
admission, such as PC destinations and unsupported shift amounts, return
`Unknown`. Malformed operands or out-of-range source literals return
`InvalidEvidence`; flag-setting mnemonics are unsupported.

Registers are `r0` through `r15`, with aliases `sl`, `fp`, `ip`, `sp`, `lr` and
`pc`. Integer literals are exact signed decimal; this initial frontend does
not admit hexadecimal or assembly expressions. Immediate instruction literals
must lie between -2147483648 and 4294967295. Semantic word conversion remains
the numeric machine's existing conversion.

Spaces, tabs and carriage returns separate tokens. Newline and semicolon
separate statements; `@` starts a comment through the next newline. Labels
occupy their own statement (`main:; mov r0, #1` is therefore valid).
Commas are required between operands. The supported metadata is `.text`,
`.align 2`, `.global NAME`, `.globl NAME`, and `.type NAME, %function`.
Alignment is a checked no-op for this four-byte instruction layout; no padding
is silently inserted. Other directives, including `.size`, are unsupported.

The entire source must be consumed. The lexer cannot emit the parser's private
end sentinel; a successful parse must return at that sentinel. Trailing invalid
text cannot be hidden behind a valid prefix. Labels are unique and metadata
references must resolve.

## Independent model and evidence binding

The model is a whitespace-separated integer document:

```text
57435052 1 2 CAPACITY DELAY_NUMERATOR DELAY_DENOMINATOR
LOWER_R0 UPPER_R0 ... LOWER_R15 UPPER_R15
IMAGE_BASE ENTRY_NAME_LENGTH ENTRY_ASCII_CODE_1 ... ENTRY_ASCII_CODE_N
```

There are exactly sixteen signed-word intervals. The denominator is positive,
the delay is nonnegative, and cache capacity follows the existing local model's
admission rules. The entry name is a length-framed ASCII identifier; for `main`
the final name fields are `4 109 97 105 110`.

Image base and entry name are independent inputs. For a nonempty program this
initial profile requires the selected entry label to resolve to the first
emitted instruction at image base. A helper function placed before the entry is
unsupported; the loader does not discard it. An empty entry name is permitted
only for an empty program; a label-only empty program may also name its entry.
Alignment, address range and drained exit are checked against the typed model.

Certificates use magic `57434343`, version 3, **profile 2**. Their body reuses the
typed profile's checked finite evidence. The first identity vector is the
canonical typed program computed from the source by the verified frontend.
The second vector is the literal integer token sequence of the independent
assembly model. There is no hash-collision assumption. Source whitespace,
comments and harmless metadata changes may reuse evidence when they produce
the same typed program. Changing instructions, image base, entry/model fields
or a rational's numerator/denominator representation requires matching new
evidence (for example, `3 2` versus `6 4`). Decimal spellings that decode to the
same integers, such as `03 2`, preserve the binding.
Typed profile-1 evidence cannot be passed off as an assembly certificate.

Malformed source/model/certificate encodings and failed evidence return
`InvalidEvidence`. Unsupported syntax profiles, instruction forms, noninitial
entry selection and exhausted checking limits return `Unknown`. Neither result
authorizes a bound. Parser fuel is a resource limit, not a theorem that every
valid input will be accepted within that budget.

## Proof and work boundary

`AssemblyLex` proves complete lexical consumption; `AssemblyParser` is generated
by Menhir and checked against its grammar. `AssemblyParse` strengthens prefix
parser correctness to exact token consumption. `AssemblyLayout` establishes
the instruction image, metadata, label positions and entry correspondence.
`AssemblyModel` preserves the independently supplied literals. The new consumer
composes these with the existing byte-independent semantic checker theorem.
Its source meaning is expressed through lexical, grammar and instruction/layout
relations, not a Haskell parsing result or a producer-supplied typed image.

The semantic checking pass and visit bound are unchanged. Frontend work is
accounted for in `F(source)`, separately from certificate decoding and
`O(S_local + nnz(A) + m + n)`. Symbol lookup and duplicate detection currently
use lists; source processing is not claimed linear. The existing certificate
decoder also scans suffix lengths. Domain-operation costs, exact arithmetic
bit costs and runtime resource limits remain explicit.

Menhir's library retains its LGPL-3.0-or-later license under
`formal/vendor/coq-menhirlib`; project adapters retain BSD-3-Clause. See the
reuse manifest and library provenance for the pinned source and generated
module compatibility adapter. All parser proofs are independently kernel
checked; the adapter changes neither grammar actions nor theorem statements.
The project grammar uses `--coq-no-complete`: successful parsing is proved
sound, while a separate parser-completeness theorem is unnecessary for
certificate acceptance. This avoids expensive unused completeness tables.
The full-input consumption proof and recursive kernel checking remain required.
