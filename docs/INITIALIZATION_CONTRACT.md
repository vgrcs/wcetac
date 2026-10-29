# Program loading and concrete entry coverage

This contract separates the concrete entry conditions of the supported machine
model from the bottom element used to start fixed-point computation. It states
the entry set independently of the abstract loader, then describes why admitted
loading must cover that set. It does not define the initial states to be
whatever `gamma(loadProgram(...))` happens to contain.

The boundary is an admitted [`Program`](../src/Arm/Program.hs) value and the
fresh sequential CPU created by `prepareAnalysis` in
[`Analysis`](../src/Analyzer/Analysis.hs). The source parser, directive layout,
symbol resolution and CFG construction are connected by the model-v17
[source contract](SOURCE_CORRESPONDENCE_CONTRACT.md). Internal instruction
encoding/decoding must preserve the admitted instruction; arbitrary assembly
text is outside the accepted source subset.

## Thesis basis and limits

The concrete value semantics in thesis §6.6.2, p.97, equation (6.7), uses total
register and data-memory maps to 32-bit words. The interval concretization and
register-product lifting are equations (6.10)–(6.15), pp.100–101. Equations
(6.17)–(6.18), p.102, state the functional abstraction and calculated-transformer
soundness condition. Those definitions provide the value meanings used here.

The initial analysis vector in equation (3.11), p.30, the entry data-flow value
in equation (5.11), p.50, and the fixed-point construction in equation (5.23),
p.65, start from analysis bottom. None of these specifies a caller's register
values, a stack address, a memory image, a return target or an initial timing
phase. Analysis bottom is not a physical machine initialization procedure.

The thesis describes instruction-memory/cache positions initially containing
`Undefined` on p.79, read-only instruction memory on p.123, and the cache-domain
bottom as empty sets on p.125. Its in-order pipeline without branch prediction
is stated in §6.8, p.126. It does not give the complete `loadProgram` definition
or a concrete entry-state coverage theorem. The specific entry convention
below records the existing implementation's model rather than attributing
additional assumptions to the manuscript.

## Independently specified entry states

Let `P` be an admitted `Program`, `W = {0,...,2^32-1}`, and let register names
be interpreted through their canonical architectural identity. An entry state
has the following properties before the first instruction executes.

**Registers.** Apply `P.regInit` in its listed order to otherwise unspecified
numeric registers; a later assignment to the same canonical register replaces
an earlier assignment. If no initializer supplies R14, its value is zero, the
model's distinguished top-level return target. R15 is then set to `P.origin`
and R13 to the existing stack-pointer value `1024`. An explicit initializer
for either register must already agree with that value; a conflicting binding
produces Unknown rather than being silently overwritten. Every remaining
unspecified numeric register may contain any word in `W`. No initial concrete
condition-flag values are prescribed. The abstract entry therefore has no
initialized comparison record; numeric CPSR initializers are outside this
contract. Absence of that record is analysis information, not a new hardware
status value. Initial flag-dependent behavior still requires a supported
transformer, and arbitrary ARM status-register encodings have no derived
`Control` interpretation here.

**Data memory.** The modeled word array has indices `0..1024`, corresponding
to aligned byte addresses `0,4,...,4096`. Begin with any total assignment of
words to those cells. Perform the concrete word writes defined by `P.constants`
in their listed order. Each write replaces its complete target word; when
writes overlap, the later write determines that cell. Other cells remain
unspecified. The initial stack pointer `1024` is a byte address inside this
memory, not a declaration that the memory contains only 1024 bytes.

**Instruction image.** Instruction `P.instructions[k]` is placed at byte address
`4*k`, starting at zero. For a nonempty image, `P.origin` selects an aligned
entry inside it; an empty image requires origin zero and contains no executable
entry instruction. Whether the frontend supports an empty program is a separate
question from constructing this empty image. Origin is not a relocation offset
to add to every instruction address. The image
is read only during admitted execution. Addresses outside the image have no
specified executable instruction in this contract. The loader's internal
opcode representation must decode to the declared instruction; an internal
encoding round trip is a prerequisite, not an ARM machine-code theorem.

**Caches and pipeline.** The instruction caches start cold, with no resident
instruction blocks. There is one active sequential core, three empty pipeline
slots and no issued instruction occurrences or target entries. The shared
stack bookkeeping is empty. The global clock and previous busy/completion
clock are zero. The timing model uses the existing `Cost.start 1 1` initial
slot property; for `WCET` this has zero accumulated task cycles, timing CPU/slot
identifier 1, no arrival, finish zero, zero delay and `busy = False`.

`Cost.start` validates its second argument but does not assign that argument
as an elapsed initial instruction cycle. A `Ready Nop` placeholder in each
slot has no occurrence and does not denote three already executed instructions.
The pipeline hazard word starts at zero. These scheduling fields are distinct
from the absent comparison record in architectural CPSR.

This specifies one initial timing phase and cold-cache configuration. It does
not establish a bound for every warm cache, arbitrary initial arbitration
phase, arbitrary caller state or concurrent writer. Extending the entry set
requires representing those additional possibilities and preserving them
through the timing analysis; coldness alone is not a theorem that it dominates
all other timed initial states.

Call the set of concrete states satisfying these conditions `InitialProgram(P)`.
It is defined by the program image and explicit entry convention, without
reference to the abstract result returned by the loader.

## Constant-image meaning

At this boundary a constant denotes a finite sequence of complete word writes.
All addresses are aligned byte addresses, and every written cell must be in
the modeled array. Size and address calculations must be checked before
machine-word conversion, so wrapping a layout calculation cannot redirect an
intended write into an unrelated cell.

- `Word w` contributes the singleton word `w`, with footprint four bytes.
- `Int i` contributes the unique word `i mod 2^32`, with footprint four bytes.
  This is the `Program` constructor's word conversion; it does not establish
  which source integer literals or directives should map to that constructor.
- A resolved `Pair name (Word w)` contributes `w`, with footprint four bytes.
  The name is retained source information, not an instruction to the loader to
  invent a new symbol resolution. Unresolved or unsupported pair contents are
  outside the admitted forms.
- `List xs` places each element immediately after the preceding element's
  checked footprint. `Array n x` repeats the same placement `n` times.
- `String s` represents byte-valued characters, followed by one null byte,
  then enough zero padding to fill the last word. Its footprint is
  `4 * ceiling((length(s)+1)/4)` bytes.

For a string word with successive bytes `b0,b1,b2,b3`, including terminator
and padding as required, the concrete word is

```text
w = b0 + 2^8*b1 + 2^16*b2 + 2^24*b3.
```

Thus `Program.String` has an explicit little-endian, null-terminated,
word-padded meaning. Byte values must lie in `0..255`; arbitrary host Unicode
characters are not silently packed as wider overlapping bit fields. Empty
strings still write one zero word. Embedded null bytes remain ordinary bytes
of `s`; the constant's footprint is based on its full supplied length.

This is a contract for the `Program.String` constructor, not for every source
directive that currently becomes one. In particular, the frontend's `.ascii`
lexing, escape handling, termination and layout correspondence require their
own audit. An assembly directive cannot acquire a null terminator or word
padding merely because the loader constructor has that meaning. The current
source-to-`Program` theorem therefore remains open for those directives; this
document does not silently identify the two languages.

## Coverage argument for admitted loading

Use the positional concretizations in
[the invariant-domain contract](INVARIANT_DOMAIN_CONTRACT.md). An unspecified
numeric storage slot has meaning `W`; an initialized word singleton has exactly
its declared word meaning. This is different from an infeasible guard
restriction or the empty collecting state.

For registers, start from one unspecified slot for every numeric register.
Every concrete initial assignment is then represented by the product. A
singleton initializer replaces one abstract slot with that singleton. By
induction over the initializer list, every concrete register assignment after
the same sequence is represented. Canonicalization makes alias spellings
address the same physical slot. The final R14 default, R15 entry and R13 stack
assignments establish the explicit caller and control conventions above.
Unsupported comparison-status initializers cannot establish a valid `CtrVal`
merely by storing their bits in a numeric interval.

For data memory, the initial abstract array's unspecified cells represent every
concrete word assignment. Suppose a partially loaded abstract image covers all
concrete images after the first `j` prescribed writes. Write `j+1` has a checked
single target address `a` and exact word `w`. Replacing abstract cell `a` with
the singleton `{w}` covers the concrete overwrite at that address. Every other
cell is unchanged in both images. This establishes the induction step and
handles overlapping writes without a disjointness assumption. The argument
uses a definite sequential write, not a join with the old value and not the
weak update for one runtime store through several possible addresses.

Recursive expansion of `List`, `Array` and `String` must produce the declared
finite writes and footprints. For strings, the byte-packing equation gives the
exact word in every cell. Bounds, alignment, supported value forms and checked
layout arithmetic are admission obligations; clipping or wrapping a constant
image cannot discharge them.

The implementation responsibilities in [`Loader`](../src/Arm/Loader.hs) are:

| Function | Responsibility |
| --- | --- |
| `entryRegisters` | Validate the register representation and each initializer; reject numeric CPSR and conflicting PC/SP bindings; apply ordered assignments and the default return target. |
| `loadProgram` | Check entry alignment/image bounds, install the resource snapshots, and construct cold caches and the initial pipeline. |
| `loadInstructions` | Check instruction-array bounds before each image write. |
| `constantBytes` and `loadConstant` | Compute recursive footprints in mathematical integers and validate the complete image against modeled word bounds before loading it. |
| `loadArray` and `loadList` | Follow the checked sequential layout; a zero-footprint repeated initializer performs no writes regardless of its count. |
| `loadString` | Check byte-valued characters and pack each chunk at bit offsets `0,8,16,24`; `loadConstant` supplies the null terminator. |

`canonicalSharedMemory` validates the resulting cell representations. These
checks have explicit unsupported outcomes; they do not assign source semantics
to malformed directives or unresolved symbols.

For instruction memory, checked placement and encoding/decoding correspondence
establish the specified read-only image. Cold cache construction must cover
the stated empty concrete cache, regardless of whether a wider abstract cache
concretization also contains other possibilities. The loaded registers,
instruction image and data memory must be installed consistently in the core,
pipeline resources and all three empty-task snapshots. Creating a pipeline
from different resource images would not follow from the component proofs.

Consequently, for a successfully admitted load from the fresh template, and
under the stated opcode, cache and pipeline component interpretations, the
required conclusion is

```text
InitialProgram(P) subset gammaState(loadProgram(P, freshTemplate)).
```

The conclusion follows from the independent entry specification and the
component construction; it is not its definition. The local certificate
checker separately checks that its designated entry annotation contains the
independently loaded state. Composing that inclusion with this coverage lemma
supplies the initial-state premise of fixed-point induction.

## Boundary of the claim

`prepareAnalysis` always loads a freshly constructed CPU. This argument does
not justify treating `loadProgram` on an arbitrary already running CPU as the
same cold entry, nor does it prove the separate multicore `resetPipeline`
operation. Admission of the loader's resource shape does not prove every
relational consistency property of a general pending pipeline state.

Source constants, directives, labels and code layout still need to correspond
to the supplied `Program`; the declared instruction stream still needs to
correspond to the source/CFG executed by the analyzer. General initial flag
semantics and ABI/caller conventions beyond the stated model also remain open.
This entry-coverage argument does not prove subsequent instruction, memory,
cache or timing-transformer soundness. Those local calculated-transformer
obligations and their composition are separate steps toward whole-analyzer
soundness.

## Source byte images, model v17

The [source contract](SOURCE_CORRESPONDENCE_CONTRACT.md) now supplies the missing
source-to-Program entry link for its admitted layout. `WordInterval lo hi` has a
four-byte footprint and denotes the concrete words in `[lo,hi]`; reversed bounds
are unsupported. The loader writes `ConVal (lo,hi)`. For partially initialized
source words, the source pass calculates the lower/upper hull in signed order: unknown low bytes use zero/255, and an unknown
high byte uses 128/127 for the lower/upper endpoint. Consequently every allowed concrete
byte completion is represented. Complete source words remain singleton values.
Legacy direct `Program` string constants keep their existing padded,
null-terminated interpretation; source `.ascii` is lowered from exact bytes and
does not use that constructor.
