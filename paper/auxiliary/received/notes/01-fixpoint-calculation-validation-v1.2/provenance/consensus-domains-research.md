# Check published mathematical terminology and presentation for a self-contained n

**Question:** Check published mathematical terminology and presentation for a self-contained note 'Fixpoint Calculation and Fixpoint Validation in Abstract Interpretation' applied to value, cache and pipeline invariants. This is a focused follow-up to a generic fixpoint note: actual abstract domains must be explicit. Research the full set of these questions in one report. (1) Moore-family completion of a family of representable concrete sets, closure/hull abstraction and the Galois insertion into closed sets; distinguish a semantic complete lattice from finite executable lists or maps. Cite primary sources with exact verified definition/proposition/theorem/equation locators when full text is available; state uncertainty rather than invent locators. (2) Nonrelational interval environments over a finite signed machine-word universe and products with exact or set-valued control/condition flags; distinguish semantic GC, executable inclusion soundness and arithmetic transfer soundness. (3) Must-residency/upper-age LRU cache abstract domains: what information unknown/absent entries and bottom express; why must-age abstraction is not may-cache analysis and need not characterize exact hit/miss behavior. Identify Ferdinand/Wilhelm or comparable primary papers and their established notation. (4) Collecting/disjunctive pipeline abstract states retaining correlated value intervals, cache summaries, pipeline phases, buffered resources and identities; explain why union of complete alternatives differs from independent projections or choosing the largest local timing value. Give original primary sources for abstract pipeline simulation/combined cache-pipeline analysis and relevant diagrams suitable to redraw with attribution. (5) Explain how these domains participate in invariant fixpoint calculation and validation, distinct from loop traversal-bound inference, program termination, timing charges or optimization. Prefer mathematical definitions/proofs and conservative source claims. Do not infer facts about any unseen Rocq implementation, do not claim historical experiments evaluate this note, and do not introduce LR service proofs or a WCET theorem. The target report should help align notation and framed source-adaptation paragraphs; the new note itself will prove the needed domain/adjunction results.

# Terminology and Presentation Check for a **Fixpoint Calculation and Validation** Note on Value, Cache and Pipeline Domains

The published literature supports the note's framing, but with one important caveat: the supplied corpus gives full-text locators for only some of the requested points, and several of the specific locators you ask for (numbered definitions/propositions in Cousot & Cousot 1979, Ferdinand/Wilhelm's original age-based analysis) are **not** present in the excerpts below. Where a locator cannot be verified from the supplied text, this report says so rather than inventing one.

## (1) Moore-family completion, closure/hull abstraction, and the semantic lattice

Cousot & Cousot establish the core result the note needs: requiring that exact invariants have an upper approximation in the abstract space, and that analysis be deterministic, forces the space of approximate assertions to be a **Moore family**, the approximation operator to be an **upper closure operator**, and the space to be a **complete lattice** [[1.1]](https://consensus.app/papers/cousot-cousot-systematic-design-of-program-analysis-frameworks/w:68286f7e-61e7-44b7-b690-057213b14eed/) [[1.2]](https://consensus.app/papers/cousot-cousot-systematic-design-of-program-analysis-frameworks/w:68286f7e-61e7-44b7-b690-057213b14eed/). They further characterize the least Moore family containing an arbitrary set of assertions and the least closure operator above an arbitrary approximation function [[1.3]](https://consensus.app/papers/cousot-cousot-systematic-design-of-program-analysis-frameworks/w:68286f7e-61e7-44b7-b690-057213b14eed/) [[1.4]](https://consensus.app/papers/cousot-cousot-systematic-design-of-program-analysis-frameworks/w:68286f7e-61e7-44b7-b690-057213b14eed/), and make the link to a computer representation via a pair of isotone adjoined functions related to Galois connections [[1.5]](https://consensus.app/papers/cousot-cousot-systematic-design-of-program-analysis-frameworks/w:68286f7e-61e7-44b7-b690-057213b14eed/) [[1.6]](https://consensus.app/papers/cousot-cousot-systematic-design-of-program-analysis-frameworks/w:68286f7e-61e7-44b7-b690-057213b14eed/).

The closure-operator view is the right vehicle for distinguishing the semantic lattice from an executable representation: an abstract domain is "just a computer representation of its logical meaning," captured by the associated closure operator on the concrete domain, and any lattice-isomorphic representation changes nothing in the abstract reasoning [[2.1]](https://consensus.app/papers/complementation-in-abstract-interpretation/w:4f1451e8-3851-4ccb-8fc8-2070be206132/) [[2.2]](https://consensus.app/papers/complementation-in-abstract-interpretation/w:4f1451e8-3851-4ccb-8fc8-2070be206132/) [[2.3]](https://consensus.app/papers/complementation-in-abstract-interpretation/w:4f1451e8-3851-4ccb-8fc8-2070be206132/). Precision order on domains corresponds to the order on closure operators [[2.4]](https://consensus.app/papers/complementation-in-abstract-interpretation/w:4f1451e8-3851-4ccb-8fc8-2070be206132/) [[2.5]](https://consensus.app/papers/complementation-in-abstract-interpretation/w:4f1451e8-3851-4ccb-8fc8-2070be206132/), and the reduced product is the glb in that lattice [[2.6]](https://consensus.app/papers/complementation-in-abstract-interpretation/w:4f1451e8-3851-4ccb-8fc8-2070be206132/) [[2.7]](https://consensus.app/papers/complementation-in-abstract-interpretation/w:4f1451e8-3851-4ccb-8fc8-2070be206132/). This is exactly the separation the note should draw between the semantic complete lattice (closed sets under the closure) and finite lists/maps that merely represent it.

*Locator caution:* the supplied excerpts give section-level pointers (Sections 5–6 of Cousot & Cousot 1979) but no verified theorem/definition numbers; the note should cite section-level locators or state uncertainty.

## (2) Nonrelational interval environments over machine words, and flag products

Miné's tutorial is the natural anchor for nonrelational domains: it presents signs, constants, intervals and congruences as non-relational domains, with pointwise binary operators and assignment by structural induction [[3.1]](https://consensus.app/papers/miné-tutorial-on-static-inference-of-numeric-invariants/w:ace6d4fe-cce5-40f1-859e-a28a28da345a/) [[3.2]](https://consensus.app/papers/miné-tutorial-on-static-inference-of-numeric-invariants/w:ace6d4fe-cce5-40f1-859e-a28a28da345a/), and it explicitly separates the semantic account from the algorithmic data-structures [[3.3]](https://consensus.app/papers/miné-tutorial-on-static-inference-of-numeric-invariants/w:ace6d4fe-cce5-40f1-859e-a28a28da345a/) [[3.4]](https://consensus.app/papers/miné-tutorial-on-static-inference-of-numeric-invariants/w:ace6d4fe-cce5-40f1-859e-a28a28da345a/). It also warns that optimality does not compose, so full-analysis results are seldom optimal even with optimal primitives [[3.5]](https://consensus.app/papers/miné-tutorial-on-static-inference-of-numeric-invariants/w:ace6d4fe-cce5-40f1-859e-a28a28da345a/) — a useful hedge for the note's soundness claims.

For the finite signed machine-word universe, the key published point is that classical interval analysis must be adapted: wrapped intervals handle fixed-width arithmetic by treating states as superpositions of signed and unsigned states, and **do not form a lattice** [[4.1]](https://consensus.app/papers/gange-navas-interval-analysis-and-machine-arithmetic-why/w:82ecc216-bf81-475a-8d67-0e136906a1ab/) [[4.2]](https://consensus.app/papers/gange-navas-interval-analysis-and-machine-arithmetic-why/w:82ecc216-bf81-475a-8d67-0e136906a1ab/), with remedies including a generalized minimal-upper-bound operator [[4.3]](https://consensus.app/papers/gange-navas-interval-analysis-and-machine-arithmetic-why/w:82ecc216-bf81-475a-8d67-0e136906a1ab/). Bit-vector-sound domains lift a math-integer-sound domain via a WRAP operation to obtain machine-arithmetic-sound transformers [[5.1]](https://consensus.app/papers/sharma-reps-sound-bitprecise-numerical-domains/w:65feab20-938a-408b-9be4-8aaafe8a545a/) [[5.2]](https://consensus.app/papers/sharma-reps-sound-bitprecise-numerical-domains/w:65feab20-938a-408b-9be4-8aaafe8a545a/), and combined bit/word domains cooperate through a reduced product [[6.1]](https://consensus.app/papers/fan-chen-program-analysis-combining-generalized-bitlevel/w:0530cd0c-1d3d-45ce-8c3e-8e698e13aa49/) [[6.2]](https://consensus.app/papers/fan-chen-program-analysis-combining-generalized-bitlevel/w:0530cd0c-1d3d-45ce-8c3e-8e698e13aa49/). This supports the note's three-way distinction: semantic Galois connection, executable inclusion soundness, and arithmetic transfer soundness are separate obligations.

## (3) Must-residency / upper-age LRU cache domains

The classical LRU analysis is an abstract interpretation that keeps, per block, a range of how many other blocks have been used more recently [[7.1]](https://consensus.app/papers/touzeau-maïza-fast-and-exact-analysis-for-lru-caches/w:ad1d68ea-cd12-49dd-b36a-8809590c1b81/); it is exact for straight-line programs but loses precision at joins, adding spurious states that can classify accesses as "unknown" [[7.2]](https://consensus.app/papers/touzeau-maïza-fast-and-exact-analysis-for-lru-caches/w:ad1d68ea-cd12-49dd-b36a-8809590c1b81/). This is the precise sense in which the must-age abstraction is **not** a may-cache analysis and need not characterize exact hit/miss behavior: exact classification requires either model checking [[7.3]](https://consensus.app/papers/touzeau-maïza-fast-and-exact-analysis-for-lru-caches/w:ad1d68ea-cd12-49dd-b36a-8809590c1b81/) [[7.4]](https://consensus.app/papers/touzeau-maïza-fast-and-exact-analysis-for-lru-caches/w:ad1d68ea-cd12-49dd-b36a-8809590c1b81/) or a refined abstract interpretation [[7.5]](https://consensus.app/papers/touzeau-maïza-fast-and-exact-analysis-for-lru-caches/w:ad1d68ea-cd12-49dd-b36a-8809590c1b81/), and LRU analysis problems are in general NP-complete [[7.6]](https://consensus.app/papers/touzeau-maïza-fast-and-exact-analysis-for-lru-caches/w:ad1d68ea-cd12-49dd-b36a-8809590c1b81/) [[8.1]](https://consensus.app/papers/monniaux-touzeau-on-the-complexity-of-cache-analysis-for-different/w:60b31648-e426-47bb-8550-f47829f86e29/).

Persistence analyses are formalized in the abstract-interpretation framework with abstract update, join, and a persistence-classification function [[9.1]](https://consensus.app/papers/stock-hahn-cache-persistence-analysis-finally-exact/w:bcd06568-17a3-4521-8bdb-76838c42c3a9/) [[9.2]](https://consensus.app/papers/stock-hahn-cache-persistence-analysis-finally-exact/w:bcd06568-17a3-4521-8bdb-76838c42c3a9/); the join defines a precision order on abstract traces [[9.3]](https://consensus.app/papers/stock-hahn-cache-persistence-analysis-finally-exact/w:bcd06568-17a3-4521-8bdb-76838c42c3a9/) [[9.4]](https://consensus.app/papers/stock-hahn-cache-persistence-analysis-finally-exact/w:bcd06568-17a3-4521-8bdb-76838c42c3a9/), and exactness is stated as a theorem requiring the abstraction to preserve classification and joins/updates to lose no extra information [[9.5]](https://consensus.app/papers/stock-hahn-cache-persistence-analysis-finally-exact/w:bcd06568-17a3-4521-8bdb-76838c42c3a9/) [[9.6]](https://consensus.app/papers/stock-hahn-cache-persistence-analysis-finally-exact/w:bcd06568-17a3-4521-8bdb-76838c42c3a9/). The proof uses Kleene's fixpoint theorem on continuous transformers [[9.7]](https://consensus.app/papers/stock-hahn-cache-persistence-analysis-finally-exact/w:bcd06568-17a3-4521-8bdb-76838c42c3a9/) [[9.8]](https://consensus.app/papers/stock-hahn-cache-persistence-analysis-finally-exact/w:bcd06568-17a3-4521-8bdb-76838c42c3a9/) — directly relevant to the note's fixpoint-validation section.

**Figure 3.** Example of control-flow graph where classical age-based &#x27;must-hit&#x27; analysis yields suboptimal results. [[7]](https://consensus.app/papers/touzeau-maïza-fast-and-exact-analysis-for-lru-caches/w:ad1d68ea-cd12-49dd-b36a-8809590c1b81/)

*How to read: A small control-flow graph with memory accesses on edges; read it as a program fragment where the classical age-based must-hit analysis gives a suboptimal classification at the join.*

*Locator caution:* the supplied excerpts reference "the classical approach [[1]](https://consensus.app/papers/cousot-cousot-systematic-design-of-program-analysis-frameworks/w:68286f7e-61e7-44b7-b690-057213b14eed/)" and "Ferdinand and Wilhelm" by name [[7.7]](https://consensus.app/papers/touzeau-maïza-fast-and-exact-analysis-for-lru-caches/w:ad1d68ea-cd12-49dd-b36a-8809590c1b81/) but do not give the primary paper's own definition or theorem numbers; the note should cite the classical analysis at the level of the secondary descriptions above, or verify the primary source separately.

## (4) Collecting/disjunctive pipeline states and combined cache–pipeline analysis

Healy et al. give the original combined treatment: caching behavior of each instruction is statically categorized, those categorizations feed a pipeline analysis of instruction sequences along paths, and a timing analyzer uses the path analysis per loop and function [[10.1]](https://consensus.app/papers/healy-whalley-integrating-the-timing-analysis-of-pipelining-and/w:9d1bf2a1-9721-4f3d-858e-0c912e672077/) [[10.2]](https://consensus.app/papers/healy-whalley-integrating-the-timing-analysis-of-pipelining-and/w:9d1bf2a1-9721-4f3d-858e-0c912e672077/) [[10.3]](https://consensus.app/papers/healy-whalley-integrating-the-timing-analysis-of-pipelining-and/w:9d1bf2a1-9721-4f3d-858e-0c912e672077/). Crucially, pipeline-stall and cache-miss penalties are **not independent** and may overlap [[10.4]](https://consensus.app/papers/healy-whalley-integrating-the-timing-analysis-of-pipelining-and/w:9d1bf2a1-9721-4f3d-858e-0c912e672077/) [[11.1]](https://consensus.app/papers/healy-arnold-bounding-pipeline-and-instruction-cache/w:28f9cfa9-dd0f-46da-b620-fa7bf3753275/) — the published justification for retaining correlated alternatives rather than taking the largest local timing value. The journal version extends this to worst- and best-case bounds [[11.2]](https://consensus.app/papers/healy-arnold-bounding-pipeline-and-instruction-cache/w:28f9cfa9-dd0f-46da-b620-fa7bf3753275/) [[11.3]](https://consensus.app/papers/healy-arnold-bounding-pipeline-and-instruction-cache/w:28f9cfa9-dd0f-46da-b620-fa7bf3753275/).

**Fig 1.** Context of our proposal. The compilation may be performed by any compiler, with any optimization options. The data cache description includes the cache organization (set-associative LRU, ACDC, etc.), its policies (write-back, write-through, write-allocate, fetch-on-write-miss, write-around, etc.), and its configuration (number of sets, ways, size, etc.). [[12]](https://consensus.app/papers/segarra-tejero-a-generic-framework-to-integrate-data-caches-in/w:f89ae7ea-70d0-4267-8d52-e6bf4d993f84/)

*How to read: A block diagram: compilation feeds a data-cache description and the program into the analysis, which produces the inputs to the timing model. Read left to right as the pipeline of inputs to the WCET framework.*

For disjunctive/collecting states, Miné's tutorial lists powerset completion, state partitioning and path partitioning as the three disjunctive-completion methods [[3.6]](https://consensus.app/papers/miné-tutorial-on-static-inference-of-numeric-invariants/w:ace6d4fe-cce5-40f1-859e-a28a28da345a/), and path-sensitive cache analysis maintains a set of cache states drawn from critical paths [[13.1]](https://consensus.app/papers/xiao-sun-pathsensitive-abstract-interpretation-for-wcet/w:a7d5cc78-5347-46b4-aafb-211150acd612/) [[13.2]](https://consensus.app/papers/xiao-sun-pathsensitive-abstract-interpretation-for-wcet/w:a7d5cc78-5347-46b4-aafb-211150acd612/). Pipeline state descriptors that abstract hazards and resource contention as formal occupancy/read-write rules are described by Tang et al. [[14.1]](https://consensus.app/papers/tang-man-pipedbt-enhancing-dynamic-binary-translation/w:f550533d-bdb8-4761-ae7f-3d18dd358582/), and split data-cache designs let an unknown heap address avoid destroying the abstract state for other areas [[15.1]](https://consensus.app/papers/schoeberl-huber-data-cache-organization-for-accurate-timing/w:c976d6e3-eea9-422e-9bdf-32399d0f06a9/) — a concrete illustration of why independent projections lose correlation.

## (5) Fixpoint calculation and validation, kept distinct from termination and timing

The domains above participate in fixpoint computation through the standard scheme: the abstract semantics is the least solution of a system of equations [[9.9]](https://consensus.app/papers/stock-hahn-cache-persistence-analysis-finally-exact/w:bcd06568-17a3-4521-8bdb-76838c42c3a9/), computed by Kleene iteration when the transformer is continuous on a finite domain [[9.7]](https://consensus.app/papers/stock-hahn-cache-persistence-analysis-finally-exact/w:bcd06568-17a3-4521-8bdb-76838c42c3a9/), with widening/narrowing needed when the domain has infinite ascending chains [[3.7]](https://consensus.app/papers/miné-tutorial-on-static-inference-of-numeric-invariants/w:ace6d4fe-cce5-40f1-859e-a28a28da345a/) [[3.8]](https://consensus.app/papers/miné-tutorial-on-static-inference-of-numeric-invariants/w:ace6d4fe-cce5-40f1-859e-a28a28da345a/). Validation is a separate obligation: soundness means every derived property is true of all executions, though some may be missed [[3.9]](https://consensus.app/papers/miné-tutorial-on-static-inference-of-numeric-invariants/w:ace6d4fe-cce5-40f1-859e-a28a28da345a/), and exactness theorems are stated as conditions on abstraction, join and update [[9.6]](https://consensus.app/papers/stock-hahn-cache-persistence-analysis-finally-exact/w:bcd06568-17a3-4521-8bdb-76838c42c3a9/).

The note should keep this apart from loop traversal-bound inference, program termination, timing charges and optimization: the corpus treats termination of equations via a separate pointwise abstraction to a Boolean lattice [[16.1]](https://consensus.app/papers/rustenholz-lópezgarcía-abstractions-of-sequences-functions-and-operators/w:2e99456c-cfb5-4c46-a6c6-a4d3d2ff8ec6/) [[16.2]](https://consensus.app/papers/rustenholz-lópezgarcía-abstractions-of-sequences-functions-and-operators/w:2e99456c-cfb5-4c46-a6c6-a4d3d2ff8ec6/), and cost/loop-acceleration applications as a distinct use of fixpoint theory [[16.3]](https://consensus.app/papers/rustenholz-lópezgarcía-abstractions-of-sequences-functions-and-operators/w:2e99456c-cfb5-4c46-a6c6-a4d3d2ff8ec6/). No supplied paper states a WCET theorem or evaluates a Rocq implementation, so the note should not claim either.
 
_These search results were found and analyzed using Consensus, an AI-powered search engine for research. Try it at https://consensus.app. © 2026 Consensus NLP, Inc. Personal, non-commercial use only; redistribution requires copyright holders’ consent._
 
## References
 
`1.` Cousot PM, Cousot R. Systematic design of program analysis frameworks. *ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages (POPL).* 1979. doi:10.1145/567752.567778
 
> [1.1] Preliminary definitions are given in Section 2 concerning the merge over all paths and (least] fixpoint program-wide analysis methods. In Section 3 we briefly define the [forward and backward) deductive semantics of programs which is later used as a formal basis in order to prove the correctness of the approximate program analysis frameworks. Section 4 very shortly recall the main elements of the lattice theoretic approach to approximate semantic analysis of programs. The design of a space of approximate assertions A is studied in Section 5. We first justify the very reasonable assumption that A must be chosen such that the exact invariant assertions of any program must have an upper approximation in A and that the approximate analysis of any program must be performed using a deterministic process. These assumptions are shown to imply that A is a Moore family, that the approximation operator (with defines the least upper approximation of any assertion] is an upper closure operator and that A is necessarily a complete lattice. (Introduction)
 
> [1.2] These assumptions are shown to imply that A is a Moore family, that the approximation operator (wich defines the least upper approximation of any assertion) is an upper closure operator and that A is necessarily a complete lattice. (Abstract)
 
> [1.3] They include the characterization of the least Moore family containing an arbitrary set of assertions, the construction of the least closure operator greater than or equal to an arbitrary approximation function, the definition of closure operators by composition, the definition of a space of approximate assertions by means of a complete join congruence relation or by means of a family of principal ideals. (Introduction)
 
> [1.4] They include the characterization of the least Moore family containing an arbitrary set of assertions, the construction of the least closure operator greater than or equal to an arbitrary approximation function, the definition of closure operators by composition, the definition of a space of approximate assertions by means of a complete join congruence relation or by means of a family of principal ideals. (Abstract)
 
> [1.5] We next show that the connection between a space of approxinlate assertions and a computer representation is naturally made using a pair of isotone adjoined functions. (Introduction)
 
> [1.6] This type of connection between two complete lattices is related to Galois connections thus making available classical mathematical results. (Introduction)
 
`2.` Complementation in Abstract Interpretation. 1997.
 
> [2.1] It is well known since Cousot and Cousot [1979] that the real essence of an abstract domain lies with the closure operator associated with the corresponding G.i. Actually, an abstract domain is just a “computer representation” of its logical meaning, namely its image in the concrete domain. (Body)
 
> [2.2] In fact, using a different but lattice-theoretic isomorphic domain changes nothing in the abstract reasoning. (Body)
 
> [2.3] More formally, on one hand, if (γ,D,C, α) is a G.i. then the closure associated with D is the operator ρ = γ ◦ α on C. On the other hand, if ρ is a closure on C and ι : ρ(C) → D is an isomorphism of complete lattices (with inverse ι) then (ι, D,C, ι ◦ ρ) is a G.i. By the above equivalence, it is not restrictive, and often more convenient, to use the closure operator approach to reason about abstract properties up to isomorphic representations of abstract domains. (Body)
 
> [2.4] It is well known [Cousot and Cousot 1979] that the order relation on uco(C) corresponds to the order by means of which abstract domains are compared with regard to their precision of representation. (Body)
 
> [2.5] More formally, if ρi ∈ uco(C) and Di ∼= ρi(C) (i = 1, 2), D1 is more precise than D2 iff ρ1 v ρ2 (i.e., ρ2(C) ⊆ ρ1(C)). (Body)
 
> [2.6] First, any domain D isomorphic to the greatest lower bound (ui∈Iρi)(C) is (isomorphic to) the well-known reduced product [Cousot and Cousot 1979] of all the domains Di. (Body)
 
> [2.7] Thus, we will denote reduced product of abstract domains by the glb symbol u. (Body)
 
`3.` Miné A. Tutorial on Static Inference of Numeric Invariants by Abstract Interpretation. *Foundations and Trends® in Programming Languages.* 2017;4:120-372. doi:10.1561/2500000034
 
> [3.1] Chapters 4 and 5 present two families of such abstractions: firstly, non-relational domains, including signs, constants, intervals, and congruences; secondly, relational domains, including affine equalities, affine inequalities, and weakly relational domains (zones, octagons, and templates). (Body)
 
> [3.2] Binary operators - ordering, meet, join, widening - are defined point-wise; assignments are based on abstract expression evaluation by structural induction; conditionals employ constraint-programming methods. (Body)
 
> [3.3] This tutorial focuses not only on the semantic aspect, but also on the algorithmic one, providing a description of the data-structures and algorithms necessary to effectively implement all our abstractions. (Abstract)
 
> [3.4] 4.8 | The data-structures and algorithms for these domains are largely independent from the choice of domain and can be factored-out. (Body)
 
> [3.5] We tried, as much as possible, to provide Galois connections and optimal value operators - based, for instance, on interval arithmetic, or basic number theory for congruences but, keeping in mind that optimality does not compose, the assignments and conditions and, ultimately, the result of the full analysis is seldom optimal. (Body)
 
> [3.6] Chapter 6 discusses abstract domain combiners that improve the precision of existing domains: firstly, the reduced product, a technique to combine two or more existing abstractions and design a more expressive analyzer in a modular way; secondly, three methods that improve the precision of a given abstraction by allowing it to express symbolic disjunctions (powerset completion, state partitioning, and path partitioning). (Body)
 
> [3.7] The interval domain features infinite increasing and descending chains, which led us to a lengthy discussion about the nature of fixpoints and how to approximate them in finite time. (Body)
 
> [3.8] We proposed several acceleration techniques based on widening and narrowing that give good results in some practical cases, being understood that the problem of optimal fixpoint approximation of general semantic functions in infinite-height domains is undecidable anyway. (Body)
 
> [3.9] We first present the theoretical bases of Abstract Interpretation: how to assign a well-defined formal semantics to programs, construct computable approximations to derive effective analyzers, and ensure soundness, i.e., any property derived by the analyzer is true of all actual executions - although some properties may be missed due to approximations, a necessary compromise to keep the analysis automatic, sound, and terminating when inferring uncomputable properties. (Abstract)
 
`4.` Gange G, Navas JA, Schachte P, Søndergaard H, Stuckey PJ. Interval Analysis and Machine Arithmetic: Why Signedness Ignorance Is Bliss. *ACM Transactions on Programming Languages and Systems.* 2015;37:1-35. doi:10.1145/2651360
 
> [4.1] The key idea of this domain, which we call 'wrapped intervals,' is that correctness and precision of analysis can be obtained by letting abstract operations deal with states that are superpositions of signed and unsigned states. (Introduction)
 
> [4.2] - -As an abstract domain, wrapped intervals do not form a lattice. (Introduction)
 
> [4.3] In particular, we show how to generalize a binary upper-bound operator to one that finds a minimal upper bound for a set of intervals, without undue precision loss. (Introduction)
 
`5.` Sharma T, Reps T. Sound Bit-Precise Numerical Domains. *Lecture notes in computer science.* 2017. doi:10.1007/978-3-319-52234-0_27
 
> [5.1] We introduce a framework that takes an abstract domain \(\mathcal {A}\) that is sound with respect to mathematical integers and creates an abstract domain \(\textit{BVS}(\mathcal {A})\) whose operations and abstract transformers are sound with respect to machine integers. (Abstract)
 
> [5.2] The abstract transformers make use of an operation \(\textit{WRAP}(\textit{av}, v)\)—where \(\textit{av} \in \mathcal {A}\) and v is a set of program variables—which performs wraparound in av for the variables in v. (Abstract)
 
`6.` Fan G, Chen L, Yin B, Zhang W, Yao P, Wang J. Program Analysis Combining Generalized Bit-Level and Word-Level Abstractions. *Proceedings of the ACM on software engineering..* 2025;2:663-685. doi:10.1145/3728905
 
> [6.1] • We propose an abstract domain named swb that retains both (1) known and unknown bits at the bit-level and ( 2) interval bounds at the word-level in different hemispheres. (Body)
 
> [6.2] They cooperate by a proven standard of reduced product operation. (Body)
 
`7.` Touzeau V, Maïza C, Monniaux DP, Reineke J. Fast and exact analysis for LRU caches. *Proceedings of the ACM on Programming Languages.* 2019;3:1-29. doi:10.1145/3290367
 
> [7.1] When it comes to LRU cache analysis, the state-of-the-art currently presents a tradeoff between precision and analysis efficiency : The classical approach to the static analysis of LRU caches [14] is a highlyefficient abstract interpretation that essentially keeps for each block a range of how many other blocks have been used more recently. (Introduction)
 
> [7.2] This analysis is exact for straight-line programs, but loses precision in general when tests are involved: the join operation adds spurious states, which may translate into classification of memory accesses as 'unknown,' whereas, with respect to the concrete semantics of G , they should be classified as 'always hit' or 'always miss'. (Introduction)
 
> [7.3] [38] proposed an exact analysis, i.e., it exactly classifies memory accesses with respect to the concrete semantics, into 'always hit', 'always miss', or 'hits or misses depending on the execution'. (Introduction)
 
> [7.4] Their approach encodes the concrete cache state transitions into a reachability problem, fed to a symbolic model checker. (Introduction)
 
> [7.5] In this paper, we develop an analysis based on abstract interpretation that comes close to the efficiency of the classical approach, while achieving exact classification of all memory accesses as the model-checking approach. (Abstract)
 
> [7.6] As a secondary contribution we show that LRU cache analysis problems are in general NP-complete. (Abstract)
 
> [7.7] The model-checking algorithm is then only applied to the relatively infrequent cases where accesses are still classified as 'unknown' by their new analysis and the classical ones by Ferdinand and Wilhelm. (Introduction)
 
`8.` Monniaux DP, Touzeau V. On the Complexity of Cache Analysis for Different Replacement Policies. *Journal of the ACM.* 2019;66:1-22. doi:10.1145/3366018
 
> [8.1] Specifically, we show that, among the common replacement policies, Least Recently Used is the only one whose analysis is NP-complete, whereas the analysis problems for the other policies are PSPACE-complete. (Abstract)
 
`9.` Stock GF, Hahn S, Reineke J. Cache Persistence Analysis: Finally Exact. *IEEE Real-Time Systems Symposium (RTSS).* 2019. doi:10.1109/rtss46320.2019.00049
 
> [9.1] Persistence analyses can be formalized within the framework of abstract interpretation [20] to reason about their correctness and precision. (Body)
 
> [9.2] Persistence abstractions ̂ C are characterized by - an abstract update functionûpdate to model the effect of a memory access, - a join operator glyph[unionsq] to combine multiple abstract traces into one at control-flow joins, and - an abstract function ̂ persistent to classify memory blocks as persistent. (Body)
 
> [9.3] Note that the join operator also defines a partial order glyph[subsetsqequal] on the abstract traces as follows: x glyph[subsetsqequal] y if and only if x glyph[unionsq] y = y . (Body)
 
> [9.4] This partial order captures the relative precision of different abstract traces, where x glyph[subsetsqequal] y implies that x is more precise analysis information than y . (Body)
 
> [9.5] Definition III.1 (Exactness of Persistence Analysis) . (Body)
 
> [9.6] Theorem III.2 (Exactness of Persistence Analysis) . (Body)
 
> [9.7] Applying (1) and (2) we show below that: where α : C → ̂ C is lifted to the required domain α : ( V → C ) → ( V → ̂ C ) as follows: The transformations to show (5) are as follows: By construction, f is continuous [22], and ˆ f is continuous as it is monotone and the abstract domain is finite. (Body)
 
> [9.8] By Kleene's fixpoint theorem ( glyph[star] ) and (5), we have: Applying (3) to (7) then yields the theorem. (Body)
 
> [9.9] Analogously to the concrete semantics, the abstract semantics is captured as the least solution ̂ R : V → ̂ C of the following set of equations: (Body)
 
`10.` Healy C, Whalley DB, Harmon MG. Integrating the timing analysis of pipelining and instruction caching. *IEEE Real-Time Systems Symposium (RTSS).* 2002. doi:10.1109/real.1995.495218
 
> [10.1] First, a method is used to analyze a program's control flow to statically categorize the caching behavior of each instruction. (Abstract)
 
> [10.2] Next, these categorizations are used in the pipeline analysis of sequences of instructions representing paths within the program. (Abstract)
 
> [10.3] A timing analyzer uses the pipeline path analysis to estimate the worst-case execution performance of each loop and function in the program. (Abstract)
 
> [10.4] Furthermore, these penalties are not independent since delays due to pipeline stalls and cache miss penalties may overlap. (Abstract)
 
`11.` Healy C, Arnold R, Mueller F, Whalley DB, Harmon MG. Bounding pipeline and instruction cache performance. *IEEE Transactions on Computers.* 1999;48:53-70. doi:10.1109/12.743411
 
> [11.1] Furthermore, these penalties are not independent since delays due to pipeline stalls and cache miss penalties may overlap. (Abstract)
 
> [11.2] This paper describes an approach for bounding the worst and best case performance of large code segments on machines that exploit both pipelining and instruction caching. (Abstract)
 
> [11.3] A timing analyzer uses the pipeline path analysis to estimate the worst and best-case execution performance of each loop and function in the program. (Abstract)
 
`12.` Segarra J, Gran Tejero R, Viñals V. A generic framework to integrate data caches in the WCET analysis of real-time systems. *Journal of Systems Architecture.* 2021;120:102304-102304. doi:10.1016/j.sysarc.2021.102304
 
`13.` Xiao S, Sun M, Zhang W, Zhan N, Lei J. Path-Sensitive Abstract Interpretation for WCET Estimation. *Proceedings of the ACM on Programming Languages.* 2026;10:125-147. doi:10.1145/3808252
 
> [13.1] To bridge the gap between scalability and accuracy, we propose a path-sensitive abstract-interpretation-based cache analysis that maintains a set of cache states drawn from critical execution paths to derive context-aware cache behavior. (Abstract)
 
> [13.2] This path-sensitive cache analysis integrates seamlessly into standard WCET frameworks, resulting in tight yet provably sound WCET bounds. (Abstract)
 
`14.` Tang T, Man Y, Zhou X, Wang D. Pipe-DBT: enhancing dynamic binary translation simulators to support pipeline-level simulation. *Automated Software Engineering.* 2025;32. doi:10.1007/s10515-025-00506-8
 
> [14.1] This method achieves a balance between accuracy and efficiency through two key techniques: (1) the design of a pipeline state descriptor called Pipsdep, which abstracts data hazards and resource contentions in the form of formal rules about resource occupancy and read/write behaviors, thereby avoiding low-level hardware details; (2) the introduction of a coroutine-based instruction execution flow partitioning mechanism that employs dynamic suspension/resumption to realize cycle-accurate scheduling in multi-stage pipelines. (Abstract)
 
`15.` Schoeberl M, Huber B, Puffitsch W. Data cache organization for accurate timing analysis. *Real-Time Systems.* 2012;49:1-28. doi:10.1007/s11241-012-9159-8
 
> [15.1] Access to an unknown address in the heap does not destroy the abstract cache state for other data areas. (Abstract)
 
`16.` Rustenholz L, López-García P, Hermenegildo MV. Abstractions of sequences, functions and operators. *International Journal on Software Tools for Technology Transfer.* 2026;28:277-301. doi:10.1007/s10009-026-00843-3
 
> [16.1] Remark 2 (Termination) We use an abstraction of the pointwise flat lattice to the pointwise Boolean lattice (on B = {⊥ , ⊤} ) to define termination of equations, via α : {⊥} ∪ X ∪ {⊤} → B , where α ( x ) = ⊤ for all x ∈ X . (Body)
 
> [16.2] If lfp Φ ♯ = ˙ ⊤ for the abstract Φ ♯ ∈ End ˙ ≤ B ( D → B ) , this guarantees that there is a unique solution f sol = lfp Φ = gfp Φ for the concrete equation Φ ∈ End ˙ ≤ L ( D → L ) (see [85]). (Body)
 
> [16.3] This has multiple applications in program analysis (e.g. cost analysis, loop acceleration, declarative language analysis) and in hybrid systems governed by differential equations. (Abstract)
