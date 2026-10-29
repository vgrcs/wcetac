# Source, image and CFG correspondence — model v17

The objective is correspondence with the thesis's declared abstract machine.
Physical-hardware applicability is outside this work's objectives. The source
boundary now has an explicit interpretation and admission checks, shared by
reference analysis, invariant production and one-pass consumption.

## Accepted source interpretation

The input is the supported symbolic assembly language, with a specified linker
layout. It is not an unspecified external executable or linker script. Text
starts at byte address zero. Instructions occupy four bytes each. Data sections
(`.data`, `.rodata`, `.bss`) follow the complete text span, in first-declaration
order; each section base satisfies its maximum requested alignment. Common
blocks follow the sections, in declaration order, with their requested byte
alignment. `main` must name an instruction. The machine retains separate
instruction and data memories; source data bytes populate data memory, including
literal-pool data declared in text. Unspecified data bytes remain arbitrary.

The current instruction image is dense. A trailing text literal pool retains
its actual text offset; text data followed by more instructions is unsupported.
Text alignment that would insert padding is also unsupported. These cases
produce `SOURCE UNKNOWN`, rather than relocating instructions or discarding
bytes. This deliberately excludes some older GCC benchmark layouts containing
pools between functions. Extending that subset requires a sparse instruction
image and corresponding occurrence/CFG addresses.

The supported storage directives have the following meanings:

| Form | Source effect |
| --- | --- |
| `.byte`, `.short`, `.word` | Emit respectively 1, 2, 4 little-endian bytes per operand, in order. Numeric width is checked. Word operands may be resolved symbols with a supported constant offset. |
| `.ascii`, `.asciz` | Emit decoded byte strings; only `.asciz` adds a zero terminator. |
| `.space`, `.zero` | Emit the requested number of bytes, with zero or an explicit byte fill. |
| `.align`, `.p2align` | Align to the specified power of two, with checked fill in data sections. |
| `.balign` | Align to the specified positive power-of-two byte boundary. |
| `.comm name,size,alignment` | Allocate distinct aligned, zero-initialized storage. No symbol receives a special address based on its spelling. |

All layout calculations use mathematical integers before bounded conversion.
Section/image bounds, duplicate symbols and unresolved references are checked.
Only explicitly listed metadata is inert. Unknown directives and unsupported
expressions produce `Unknown`. `.bss` admits only zero contents. No absent
function body is replaced by a summary.

Parsing consumes every statement, including trailing operands. `@` comments
are lexical comments; semicolons separate statements. Byte escapes are decoded
before layout; unescaped characters must be ASCII. The supported escapes follow
the [GNU assembler string specification](https://sourceware.org/binutils/docs/as/Strings.html);
unknown escapes are unsupported. Register ranges and numeric conversions are
checked. Unwind
annotations such as `.save`, `.pad` and `.setfp` are metadata, so they contribute
neither an instruction nor four bytes to the image. Four-operand `mov` is not
silently reduced to a two-operand instruction.

## Preservation argument

Let `Layout(S)` denote the source interpretation above, independently of the
abstract loader. Its instruction occurrences are `(4*i, instruction_i)` and
its byte constraints assign values only to initialized byte positions.

1. **Parsing.** Each admitted statement yields exactly its declared instruction,
   label or directive; comments/metadata have no machine effect. Whole-statement
   consumption prevents a successfully parsed prefix from dropping operands.
2. **Offsets and labels.** Induction over the ordered statements maintains each
   section's next offset and a unique label binding. A storage directive advances
   by its exact byte count; metadata does not advance it. Section placement adds
   the chosen aligned base. Deferred relocation uses those final bindings.
   Branch displacements are `target - occurrenceAddress`; literal loads use
   `symbolAddress + byteOffset`. Neither operation uses a repeated-symbol index.
3. **Byte constraints.** Initializers are materialized in source order after
   relocation. Different initializers must not assign the same byte. For a word
   with initialized byte positions `K`, define

   ```text
   lo = signed(word with unspecified low bytes = 0, high byte = 128)
   hi = signed(word with unspecified low bytes = 255, high byte = 127).
   ```

   A known high byte is retained in both words; only an unspecified high byte
   uses 128/127. This accounts for the domain's signed interval order.
   Every concrete completion of the unspecified bytes lies in `[lo,hi]`.
   Complete words give singleton constants; incomplete words give `WordInterval`.
   This is the interval hull of the byte constraints, not invented zero padding.
   The loader checks the interval and installs its `ConVal` abstraction. Composed
   with the v16 entry argument, `InitialSource(S)` is included in the loaded
   abstract state. The hull can lose correlations and precision, which is safe.
4. **Instruction image.** The dense-image admission equation equates the next
   text offset with four times the number of instructions. Therefore the loaded
   image, saved occurrence addresses and source instruction list agree. The same
   list is passed to relation construction; there is no post-load filtering.
5. **Original relations.** `validateProgramRelations` independently enumerates
   the instruction occurrences and their immediate successors: fallthrough,
   direct branch, both complementary conditional edges, call, or admitted return.
   It compares instruction identity, source, destination and edge role against
   the constructed relations. Missing/extra occurrences or transitions cannot
   be justified by certificate annotations.
6. **Structured CFG.** `validateCFGRelations` checks the structured graph's
   executable continuations against those relations, accounting for the caller
   stack and return continuation. It checks the loaded entry point and does not
   treat falling out of the instruction image as successful termination. Loops
   use finite visited control configurations; they are not unfolded according to
   execution counts. Unsupported graph/context shapes give `Unknown`. The
   reference reduction route repeats coverage checking after expanding each
   grouped straight-line block back into its original instruction occurrences;
   instruction identity, endpoints and control boundaries must agree.

Equality of these local control-transition equations preserves the collecting
finite-prefix semantics by fixed-point induction. In particular, graph admission
does not depend on the producer finding the least value invariant.

The last two checks are semantic admission checks derived from the program,
performed before invariant discovery or certificate checking. They establish
control-transition coverage for the admitted graph; they do not assume that
an actual-PC mismatch discovered during execution can repair a missing edge.
The existing occurrence/guard/return checks then connect each admitted edge to
its instruction transformer. For a numeric PC-writing form, the syntactic
fallthrough is an obligation: every feasible abstract successor must compute
that exact destination, or analysis/checking gives Unknown. It is not a claim
that arbitrary PC writes fall through. Such instructions remain separate
transfers in reduction, preserving that check at the original occurrence.
Fixed-point induction and the local consumer's closure obligations remain
unchanged. More precisely, for each feasible local result at source point `p`,
the computed PC must be the singleton `{4*q}` for the checked successor `q`;
root return instead requires `{0}`, and an ordinary return uses the caller
continuation. Transformer containment then places every represented concrete
target at that same successor. A later PC write cannot conceal failure of this
premise because possible PC writers remain separate transfers.

## Implementation and evidence

- `Arm.Parser`: ordered statements, lexical and operand preservation.
- `Arm.SourceLayout`: checked section offsets, symbols, relocation and byte hulls.
- `Arm.Assembler`: one active parser/layout boundary for both analysis routes.
- `Arm.Loader`: checked interval installation and the existing entry contract.
- `Arm.Instruction.instructionWrites`: shared retirement writes and PC-write
  reduction boundaries; ordinary PC reads remain composable.
- `Analyzer.RelationalAbs`: source-occurrence relation validation.
- `Analyzer.MOP` and `Analyzer.Analysis`: structured continuation coverage and
  entry validation, before analysis.

`SourceParserTests`, `SourceLayoutTests` and `SourceCFGTests` preserve independent
witnesses, including deliberately incomplete/altered graphs. Existing branch,
call, loop, invariant, timing and certificate regressions remain required.
Tests check implementation correspondence; the preservation and containment
argument above supplies the mathematical obligations, rather than benchmark
agreement.

Certificates use model v17 with `source-correspondence1`. The wire format is
unchanged, but earlier evidence must be regenerated because layout, initialized
values and CFG admission changed. One-pass validation remains opt-in. Complete
stage/cache/hazard/flush correspondence and its timing interpretation are the
next machine-model obligations; this source iteration does not claim that the
whole-analyzer soundness argument is complete.
