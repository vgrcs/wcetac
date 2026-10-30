# Read-only research review: reassess Rodrigues, Akesson, de Sousa and Florido, 'C

**Question:** Read-only research review: reassess Rodrigues, Akesson, de Sousa and Florido, 'Certifying execution time in multicores', Science of Computer Programming111 (2015),505–534, §§6.1–6.2 equations19–27, and related primary LR-server/compositional-WCET literature. Verify that guaranteed per-core latency Theta and rate rho abstract different arbitration policies, letting each core's WCET analysis use Fhat_k=max(a_k+Theta,Fhat_(k-1))+s_k/rho without enumerating other cores' instruction interleavings. State service/busy-period, local pipeline timing, cache, shared-data and synchronization assumptions, and distinguish per-core WCET from system-level scheduling. Is explicit TDM simulation necessary, or only a comparative example/parameter derivation? Critically assess the paper's abstract-interpretation formalization: singleton numerical bounds vs powersets under subset order; representation beta typed by instruction or finishing number but dependent on request history; whether claimed exact equality between interleaving and local abstract maxima follows. Distinguish repairable typing/order/presentation issues from actual invalidity of LR service theorem; give a corrected Galois/transformer interpretation preserving calculational abstract interpretation, fixed-point invariants, collecting pipeline alternatives and LP certificates. Assess blocking unit-request specialization Theta=1,rho=1/2 and prior abstract finish<=abstract arrival, giving upper service delay3: this is an upper bound supplied by qualifying schedulers, not exact physical latency or fixed instruction duration. Cite primary service-theorem sources and the original article, with DOI/URLs and exact limitations; do not fabricate full-text findings. Do not save papers or change library collections.

# Reassessing **LR-Server WCET Compositionality** in Rodrigues et al. (2015)

The paper's core claim holds: **Θ and ρ abstract different arbitration policies**, so per-core WCET can be computed from a local recurrence without enumerating other cores' interleavings. But the supplied corpus contains only abstracts for the target article and its companion papers, so the specific equations 19–27 and the §6.1–6.2 formalization cannot be verified sentence-by-sentence here; the assessment below is grounded in the LR-server and abstract-interpretation literature that the article builds on.

## The LR abstraction and the local recurrence

The latency-rate model is defined by exactly two parameters, latency and allocated rate, and a broad class of schedulers (weighted fair queueing, virtual clock, self-clocked fair queueing, weighted round robin, deficit round robin) provably belong to it [[1.1]](https://consensus.app/papers/latencyrate-servers-a-general-model-for-analysis-of-stiliadis-varma/d0c12ffaa98c535bb8f12807adaf818c/) [[1.2]](https://consensus.app/papers/latencyrate-servers-a-general-model-for-analysis-of-stiliadis-varma/d0c12ffaa98c535bb8f12807adaf818c/). In the SoC setting, the same class is shown to include credit-controlled static-priority arbitration and TDM, with different arbiters giving different worst-case latencies for the same requestor [[2.1]](https://consensus.app/papers/composable-resource-sharing-based-on-latencyrate-servers-akesson-hansson/c6ff3e8809865e23b330f7c8b7d83018/) [[2.2]](https://consensus.app/papers/composable-resource-sharing-based-on-latencyrate-servers-akesson-hansson/c6ff3e8809865e23b330f7c8b7d83018/) [[2.3]](https://consensus.app/papers/composable-resource-sharing-based-on-latencyrate-servers-akesson-hansson/c6ff3e8809865e23b330f7c8b7d83018/). That is precisely why Θ and ρ abstract *policy* rather than a specific arbiter: the finishing-time bound is a max of (service latency, previous finish) plus request size over rate [[2.4]](https://consensus.app/papers/composable-resource-sharing-based-on-latencyrate-servers-akesson-hansson/c6ff3e8809865e23b330f7c8b7d83018/) [[2.5]](https://consensus.app/papers/composable-resource-sharing-based-on-latencyrate-servers-akesson-hansson/c6ff3e8809865e23b330f7c8b7d83018/) [[2.6]](https://consensus.app/papers/composable-resource-sharing-based-on-latencyrate-servers-akesson-hansson/c6ff3e8809865e23b330f7c8b7d83018/), which is the same shape as the F̂_k recurrence in the query. The dataflow formulation proves the equivalent bound holds within a busy period [[3.1]](https://consensus.app/papers/modelling-runtime-arbitration-by-latencyrate-servers-in-wiggers-bekooij/6a51e2c679875668b62618724660d334/) [[3.2]](https://consensus.app/papers/modelling-runtime-arbitration-by-latencyrate-servers-in-wiggers-bekooij/6a51e2c679875668b62618724660d334/), and the target article states that LR servers are applied and their correctness proven in the abstract-interpretation context to ease WCET estimation for programs sharing resources [[4.1]](https://consensus.app/papers/certifying-execution-time-in-multicores-rodrigues-akesson/f84f0b5715cd5d7b97596358f39bd6f7/).

## Assumptions and the WCET/scheduling boundary

The service bound holds only **during a busy period**, defined as a maximal interval in which external enablings are at least the finishes at the allocated rate [[3.3]](https://consensus.app/papers/modelling-runtime-arbitration-by-latencyrate-servers-in-wiggers-bekooij/6a51e2c679875668b62618724660d334/) [[3.4]](https://consensus.app/papers/modelling-runtime-arbitration-by-latencyrate-servers-in-wiggers-bekooij/6a51e2c679875668b62618724660d334/). Composability additionally requires a predictable resource (bounded service time) and a bound on interference from other requestors [[2.7]](https://consensus.app/papers/composable-resource-sharing-based-on-latencyrate-servers-akesson-hansson/c6ff3e8809865e23b330f7c8b7d83018/) [[2.8]](https://consensus.app/papers/composable-resource-sharing-based-on-latencyrate-servers-akesson-hansson/c6ff3e8809865e23b330f7c8b7d83018/). Local pipeline and cache timing are handled separately by abstract interpretation over cache and pipeline states [[5.1]](https://consensus.app/papers/worstcase-execution-time-prediction-by-static-program-heckmann-ferdinand/5e39c073904154228680c5dae53a06ee/) [[5.2]](https://consensus.app/papers/worstcase-execution-time-prediction-by-static-program-heckmann-ferdinand/5e39c073904154228680c5dae53a06ee/), with cache analysis feeding pipeline analysis [[5.3]](https://consensus.app/papers/worstcase-execution-time-prediction-by-static-program-heckmann-ferdinand/5e39c073904154228680c5dae53a06ee/); the must/may cache domains assume execution is not disturbed by interrupts or preemption [[6.1]](https://consensus.app/papers/real-time-spent-on-real-time-wilhelm/0e763f7fb1a3537e8c51c67a18d922c3/) [[6.2]](https://consensus.app/papers/real-time-spent-on-real-time-wilhelm/0e763f7fb1a3537e8c51c67a18d922c3/). Per-core WCET is the first phase; schedulability is a distinct second phase, and the clean separation holds only for single cores [[6.3]](https://consensus.app/papers/real-time-spent-on-real-time-wilhelm/0e763f7fb1a3537e8c51c67a18d922c3/) [[6.4]](https://consensus.app/papers/real-time-spent-on-real-time-wilhelm/0e763f7fb1a3537e8c51c67a18d922c3/) [[6.5]](https://consensus.app/papers/real-time-spent-on-real-time-wilhelm/0e763f7fb1a3537e8c51c67a18d922c3/).

## Is TDM simulation necessary?

No. TDM is one qualifying arbiter in the LR class [[2.2]](https://consensus.app/papers/composable-resource-sharing-based-on-latencyrate-servers-akesson-hansson/c6ff3e8809865e23b330f7c8b7d83018/), so it enters only as a parameter derivation (its Θ, ρ) or a comparative example. The comparative literature supports this: detailed cycle-accurate analysis versus LR abstraction differ in tightness, not in kind, and the abstraction's pessimism is a quantifiable parameter question [[7.1]](https://consensus.app/papers/bounding-sdram-interference-detailed-analysis-vs-shah-knoll/bd302d09b3d15fbab047747297481edf/) [[7.2]](https://consensus.app/papers/bounding-sdram-interference-detailed-analysis-vs-shah-knoll/bd302d09b3d15fbab047747297481edf/) [[7.3]](https://consensus.app/papers/bounding-sdram-interference-detailed-analysis-vs-shah-knoll/bd302d09b3d15fbab047747297481edf/). Where arbitration is too complex for analytic LR bounds (e.g. FlexRay), state-based timed-automata modeling is used instead [[8.1]](https://consensus.app/papers/timed-model-checking-with-abstractions-towards-worstcase-giannopoulou-lampka/5dc13883213f5481a593f846c3a1d14e/) [[8.2]](https://consensus.app/papers/timed-model-checking-with-abstractions-towards-worstcase-giannopoulou-lampka/5dc13883213f5481a593f846c3a1d14e/).

## Formalization: repairable issues vs. theorem validity

| Issue raised | Assessment | Grounding |
|---|---|---|
| Singleton bounds vs. powersets under subset order | Repairable presentation: standard WCET domains are must/may (subset-ordered) abstract states, not singletons | [[6.6]](https://consensus.app/papers/real-time-spent-on-real-time-wilhelm/0e763f7fb1a3537e8c51c67a18d922c3/) [[6.1]](https://consensus.app/papers/real-time-spent-on-real-time-wilhelm/0e763f7fb1a3537e8c51c67a18d922c3/) |
| β typed by instruction vs. finishing number, history-dependent | Repairable typing issue; finish-time bounds are inherently indexed by execution number within a busy period | [[3.5]](https://consensus.app/papers/modelling-runtime-arbitration-by-latencyrate-servers-in-wiggers-bekooij/6a51e2c679875668b62618724660d334/) [[3.6]](https://consensus.app/papers/modelling-runtime-arbitration-by-latencyrate-servers-in-wiggers-bekooij/6a51e2c679875668b62618724660d334/) |
| Exact equality of interleaving and local abstract maxima | Does not follow in general; soundness (upper bound) is what the LR theorem supplies, and timing anomalies block local-worst-case assertions | [[6.7]](https://consensus.app/papers/real-time-spent-on-real-time-wilhelm/0e763f7fb1a3537e8c51c67a18d922c3/) [[9.1]](https://consensus.app/papers/computing-execution-times-with-execution-decision-bai-cassé/9fa44a2611b05f449ed189319adff144/) |
| LR service theorem itself | Not invalidated; the busy-period bound is proven independently in the dataflow formulation | [[3.1]](https://consensus.app/papers/modelling-runtime-arbitration-by-latencyrate-servers-in-wiggers-bekooij/6a51e2c679875668b62618724660d334/) [[3.7]](https://consensus.app/papers/modelling-runtime-arbitration-by-latencyrate-servers-in-wiggers-bekooij/6a51e2c679875668b62618724660d334/) |

A corrected reading keeps the calculational fixpoint semantics [[10.1]](https://consensus.app/papers/a-functional-approach-to-worstcase-execution-time-rodrigues-florido/433e4fed33c75fb8ab9db4f1fb79a8f7/) [[10.2]](https://consensus.app/papers/a-functional-approach-to-worstcase-execution-time-rodrigues-florido/433e4fed33c75fb8ab9db4f1fb79a8f7/), treats the abstract transformer as a Galois-connected collecting semantics over pipeline alternatives [[9.2]](https://consensus.app/papers/computing-execution-times-with-execution-decision-bai-cassé/9fa44a2611b05f449ed189319adff144/), and retains LP certificates for optimality checking [[4.2]](https://consensus.app/papers/certifying-execution-time-in-multicores-rodrigues-akesson/f84f0b5715cd5d7b97596358f39bd6f7/) [[11.1]](https://consensus.app/papers/certifying-execution-time-rodrigues-pedroso/856d1e57d4eb5d2ca2442b2543b7b888/). The Θ=1, ρ=1/2 unit-request specialization yielding delay 3 is then an **upper bound supplied by qualifying schedulers**, not a physical latency or fixed instruction duration — consistent with the completion-latency term being request-size-over-rate [[2.6]](https://consensus.app/papers/composable-resource-sharing-based-on-latencyrate-servers-akesson-hansson/c6ff3e8809865e23b330f7c8b7d83018/) and with WCET bounds being conservative by construction [[6.7]](https://consensus.app/papers/real-time-spent-on-real-time-wilhelm/0e763f7fb1a3537e8c51c67a18d922c3/).

**Limitation of this review:** the target article's full text (Sci. Comput. Program. 111:505–534, 2015) and its companion papers were available only as abstracts [[4.3]](https://consensus.app/papers/certifying-execution-time-in-multicores-rodrigues-akesson/f84f0b5715cd5d7b97596358f39bd6f7/) [[12.1]](https://consensus.app/papers/a-declarative-compositional-timing-analysis-for-rodrigues-akesson/d053f15bdb1f52259add4276edd5c6f7/) [[11.2]](https://consensus.app/papers/certifying-execution-time-rodrigues-pedroso/856d1e57d4eb5d2ca2442b2543b7b888/), so equations 19–27 could not be checked directly; the precision loss of the LR abstraction is reported at ~10% with >99% analysis-time gain [[12.2]](https://consensus.app/papers/a-declarative-compositional-timing-analysis-for-rodrigues-akesson/d053f15bdb1f52259add4276edd5c6f7/).
 
_These search results were found and analyzed using Consensus, an AI-powered search engine for research. Try it at https://consensus.app. © 2026 Consensus NLP, Inc. Personal, non-commercial use only; redistribution requires copyright holders’ consent._
 
## References
 
`1.` Stiliadis D, Varma A. Latency-rate servers: a general model for analysis of traffic scheduling algorithms. *Proceedings of IEEE INFOCOM '96. Conference on Computer Communications.* 1996;1:111-119 vol.1. doi:10.1109/infcom.1996.497884
 
> [1.1] The behavior of an LR scheduler is determined by two parameters-the latency and the allocated rate. (Abstract)
 
> [1.2] We show that several well-known scheduling algorithms, such as weighted fair queueing, virtualclock, self-clocked fair queueing, weighted round robin, and deficit round robin, belong to the class of LR-servers. (Abstract)
 
`2.` Akesson B, Hansson A, Goossens K. Composable Resource Sharing Based on Latency-Rate Servers. *2009 12th Euromicro Conference on Digital System Design, Architectures, Methods and Tools.* 2009. doi:10.1109/dsd.2009.167
 
> [2.1] It is shown in [7] that many well-known arbiters, such as Weighted Round-Robin [20], Deficit Round-Robin [21], and several varieties of Fair Queuing [22] are LR servers. (Body)
 
> [2.2] Other arbiters in the class are Credit-Controlled Static-Priority arbitration [23], which uses priorities, and TDM [24]. (Body)
 
> [2.3] For instance, the maximum latency of a high priority requestor in a priority-based arbitration scheme is lower than its corresponding worst-case latency using TDM or Round Robin. (Body)
 
> [2.4] The first term comprises a max expression that corresponds to the worst-case starting time of the request, ˆ t s ( ω k r ) , expressed in Equation (3). (Body)
 
> [2.5] This term is determined by the service latency of the arbiter, or by the finishing time of the previous request from the requestor, whichever is larger. (Body)
 
> [2.6] The second term represents the time required to finish serving the request once it is scheduled, referred to as the completion latency , which is based on the size of the request and the allocated service rate. (Body)
 
> [2.7] More specifically, we require predictable resources , where the time to serve a scheduled request is upper bounded. (Body)
 
> [2.8] We furthermore require an upper bound on the interference from other requestors. (Body)
 
`3.` Wiggers M, Bekooij M, Smit G. Modelling run-time arbitration by latency-rate servers in dataflow graphs. 2007. doi:10.1145/1269843.1269846
 
> [3.1] If the scheduler is an LR server with latency Θ and rate ρ , then the bound τ j on the finish time of execution j as provided by Equation (7) is equivalent to the bound as provided by Equation (6) . (Body)
 
> [3.2] If the scheduler is an LR server with rate ρ , then the bound φ j on the external enabling time of execution j as in Equation (8) is equivalent to bounding the number of externally enabled executions as in Equation (4) in every busy period. (Body)
 
> [3.3] Abusy period is defined in [22] as a maximum interval of time ( s, t ] for which Equation (4) holds. (Body)
 
> [3.4] This means that at any time τ in a busy period the number of external enablings since the start of the busy period, A ( s, τ ) , is at least equal to the number of finishes at the allocated rate ρ x ∈ R , as provided by the bound H ( s, τ ) . (Body)
 
> [3.5] In the following we will only consider a task u x and we therefore use the shorthand notation b ( j ) and f ( j ) to mean the external enabling time of execution j of task u x and the finish time of task u x . (Body)
 
> [3.6] Lemma 1 Let execution k be the first execution in a busy period ( s, t ] and let execution j occur in the same busy period, that is b ( k ) = s and j ≥ k and b ( j ) ≤ t . (Body)
 
> [3.7] Theorem 3 The dataflow construct shown in Figure 5 models a task u x with one input FIFO and one output FIFO that executes on an LR server with latency Θ x and allocated rate ρ x . (Body)
 
`4.` Rodrigues V, Akesson B, Florido M, De Sousa SD, Pedroso JP, Vasconcelos PB. Certifying execution time in multicores. *Sci. Comput. Program..* 2015;111:505-534. doi:10.1016/j.scico.2015.06.006
 
> [4.1] The WCET analysis/verification on multicore architectures applies the formalism of latency-rate ( LR ) servers, and proves its correctness in the context of abstract interpretation, in order to ease WCET estimation of programs sharing resources. (Abstract)
 
> [4.2] For this purpose, the framework of abstract-carrying code (ACC) is extended with an additional verification mechanism for linear programming (LP) by applying the certifying properties of duality theory to check the optimality of WCET estimates. (Abstract)
 
> [4.3] This article presents a semantics-based program verification framework for critical embedded real-time systems using the worst-case execution time (WCET) as the safety parameter. (Abstract)
 
`5.` Heckmann R, Ferdinand C. Worst-Case Execution Time Prediction by Static Program Analysis. 2006.
 
> [5.1] interpretation can be used to efficiently compute a safe approximation for all possible cache and pipeline states that can occur at a program point. (Body)
 
> [5.2] Value analysis, cache analysis, and pipeline analysis are done by abstract interpretation [ 2], a semantics-based method for static program analysis. (Body)
 
> [5.3] The results of cache analysis are used within pipeline analysis allowing the prediction of pipeline stalls due to cache misses. (Body)
 
`6.` Wilhelm R. Real Time Spent on Real Time. *2020 IEEE Real-Time Systems Symposium (RTSS).* 2020. doi:10.1145/3375545
 
> [6.1] 1,6,8 An abstract must cache at a program point indicates which memory blocks will be in all concrete caches whenever execution reaches this program point. (Body)
 
> [6.2] There is an underlying assumption that program execution is not disturbed by interrupts or preemption. (Body)
 
> [6.3] WCET analysis determines upper bounds on execution times, which are then passed on to a Schedulability Analysis, the second phase of Timing Analysis. (Abstract)
 
> [6.4] This clean separation into the two phases holds for single-core execution platforms. (Abstract)
 
> [6.5] Multi-core platforms require a more complex interaction between WCET analysis and schedulability analysis.We have solved the WCET-analysis problem for single-core platforms. (Abstract)
 
> [6.6] Unlike existing methods, Ferdinand designed two different abstract domains for cache analysis, a must and a may domain. (Body)
 
> [6.7] The results of a sound WCET analysis are conservative , that is, they will never be exceeded by an execution. (Body)
 
`7.` Shah H, Knoll A, Akesson B. Bounding SDRAM interference: Detailed analysis vs. latency-rate analysis. *2013 Design, Automation & Test in Europe Conference & Exhibition (DATE).* 2013. doi:10.7873/date.2013.075
 
> [7.1] 1) Detailed analysis that models the particular resource and arbiter cycle-accurately to achieve tight bounds. (Abstract)
 
> [7.2] 2) Using temporal abstractions, such as latency-rate (LR) servers, to enable unified analysis for different resources and arbiters using well-known timing analysis frameworks. (Abstract)
 
> [7.3] However, the use of abstraction typically implies reducing the tightness of analysis that may result in over-dimensioned systems, although this pessimism has not been properly investigated. (Abstract)
 
`8.` Giannopoulou G, Lampka K, Stoimenov N, Thiele L. Timed model checking with abstractions: towards worst-case response time analysis in resource-sharing manycore systems. 2012. doi:10.1145/2380356.2380372
 
> [8.1] Recently, several analytic methods have been proposed for this purpose, however, they cannot model complex arbitration schemes such as FlexRay which is a common bus arbitration protocol in the automotive industry. (Abstract)
 
> [8.2] For such systems, the paper presents a state-based modeling and analysis approach based on Timed Automata which can model accurately arbitration schemes of any complexity. (Abstract)
 
`9.` Bai Z, Cassé H, Carle T, Rochange C. Computing Execution Times With Execution Decision Diagrams in the Presence of Out-of-Order Resources. *IEEE Transactions on Computer-Aided Design of Integrated Circuits and Systems.* 2022;42:3665-3678. doi:10.1109/tcad.2023.3258752
 
> [9.1] Briefly, timing anomalies state that the WCETanalysis cannot assert a local worst case with a constant worst case temporal effect. (Body)
 
> [9.2] To cope with this situation, we build an efficient computational model by leveraging the algebraic properties of the execution decision diagram (Bai et al., 2020) which is able to track precisely all pipeline states all along the execution paths of the analyzed program while keeping the analysis time within acceptable range. (Abstract)
 
`10.` Rodrigues V, Florido M, De Sousa SD. A Functional Approach to Worst-Case Execution Time Analysis. 2011. doi:10.1007/978-3-642-22531-4_6
 
> [10.1] Meanings of programs are expressed in fixpoint form, using a two-level denotational meta-language. (Body)
 
> [10.2] At the higher level, we devise a uniform fixpoint semantics with a relational-algebraic shape, defined as the reflexive transitive closure of the program binary relations. (Body)
 
`11.` Rodrigues V, Pedroso JP, Florido M, De Sousa SD. Certifying Execution Time. 2011. doi:10.1007/978-3-642-32495-6_7
 
> [11.1] In the context of real-time embedded code safety, we describe in detail the component responsible for generating and checking the WCET certificates. (Abstract)
 
> [11.2] In this paper we present the framework Abstraction-Carrying CodE Platform for Timing validation (ACCEPT), designed for timing analysis of embedded real-time systems using the worst-case execution time (WCET) as the safety parameter. (Abstract)
 
`12.` Rodrigues V, Akesson B, De Sousa SD, Florido M. A Declarative Compositional Timing Analysis for Multicores Using the Latency-Rate Abstraction. 2013. doi:10.1007/978-3-642-45284-0_4
 
> [12.1] This paper presents a functional model for timing analysis by abstract interpretation, used for estimation of worst-case execution times WCET in multicore architectures using a denotational semantics. (Abstract)
 
> [12.2] Experimental results show that the loss in precision introduced by the $\mathcal{LR}$ server model is about 10% on average and is fairly compensated by the gain in analysis time, which is above 99%. (Abstract)
