#!/usr/bin/env python3
"""Check finite mathematical witnesses for the manuscript correction register.

These are finite counterexamples to stated implications and exact evaluations
of selected printed definitions, not calls to the analyzer or a proof of its
soundness. No solver or benchmark is involved.
See docs/MANUSCRIPT_REVIEW.md for hypotheses, page references and qualifications.
"""
import argparse
from fractions import Fraction
from itertools import combinations
import json


def require(condition, explanation):
    if not condition:
        raise AssertionError(explanation)


def powerset(values):
    values = tuple(values)
    return [frozenset(xs) for n in range(len(values) + 1)
            for xs in combinations(values, n)]


def dot(xs, ys):
    return sum(x * y for x, y in zip(xs, ys))


def determinant(matrix):
    if not matrix:
        return 1
    return sum((-1) ** j * entry * determinant(
        [row[:j] + row[j + 1:] for row in matrix[1:]])
        for j, entry in enumerate(matrix[0]))


def lp_witness():
    # p+q=1 represented by two inequalities; independent unit capacities.
    a = [[1, 1], [-1, -1], [1, 0], [0, 1]]
    b, c = [1, -1, 1, 1], [2, 1]
    x, y = [0, 1], [2, 0, 0, -1]
    ax = [dot(row, x) for row in a]
    ya = [dot(y, column) for column in zip(*a)]
    require(all(v <= bound for v, bound in zip(ax, b)), "primal feasibility")
    require(all(v >= cost for v, cost in zip(ya, c)), "printed dual inequality")
    require(dot(c, x) == dot(y, b) == 1, "printed objective equalities")
    require(y[-1] < 0, "the omitted upper-bound multiplier sign is violated")
    better = [1, 0]
    require(all(dot(row, better) <= bound for row, bound in zip(a, b)),
            "better primal is feasible")
    require(dot(c, better) == 2, "true optimum is attained")
    # Correct dual is nonnegative and proves objective <=2 for every feasible x.
    valid_dual = [1, 0, 1, 0]
    require([dot(valid_dual, col) for col in zip(*a)] == c, "correct dual columns")
    require(min(valid_dual) >= 0 and dot(valid_dual, b) == 2, "correct dual bound")
    minors = []
    for size in range(1, min(len(a), len(a[0])) + 1):
        for rows in combinations(range(len(a)), size):
            for cols in combinations(range(len(a[0])), size):
                minors.append(determinant([[a[i][j] for j in cols] for i in rows]))
    require(set(minors) <= {-1, 0, 1}, "counterexample matrix is TU")
    return {"printed_checks_accept": True, "claimed_optimum": 1,
            "actual_optimum": 2, "invalid_capacity_multiplier": -1,
            "square_minors_checked": len(minors)}


def fixpoint_witness():
    concrete = powerset(range(5))

    def alpha(xs):
        return frozenset(range(min(xs), max(xs) + 1)) if xs else frozenset()

    abstract = set(map(alpha, concrete))

    def f(xs):
        return frozenset({0, 2} | ({4} if 1 in xs else set()))

    def f_sharp(xs):
        return alpha(f(xs))  # gamma is set inclusion for interval representations

    for xs in concrete:
        for interval in abstract:
            require((alpha(xs) <= interval) == (xs <= interval), "Galois adjunction")
        for ys in concrete:
            require(not xs <= ys or f(xs) <= f(ys), "concrete transformer monotone")
    for interval in abstract:
        require(f(interval) <= f_sharp(interval), "best transformer is sound")

    def iterate(function):
        current = frozenset()
        history = [current]
        for _ in range(10):
            successor = function(current)
            history.append(successor)
            if successor == current:
                return current, history
            current = successor
        raise AssertionError("finite witness did not stabilize")

    concrete_fp, concrete_history = iterate(f)
    abstract_fp, abstract_history = iterate(f_sharp)
    require(alpha(concrete_fp) < abstract_fp, "sound approximation is not complete")
    seed = frozenset({0, 2})
    require(alpha(f(seed)) < f_sharp(alpha(seed)), "commutation equality fails")
    return {"concrete_iteration": list(map(sorted, concrete_history)),
            "abstract_iteration": list(map(sorted, abstract_history)),
            "alpha_concrete_fixpoint": sorted(alpha(concrete_fp)),
            "abstract_fixpoint": sorted(abstract_fp),
            "adjunction_pairs_checked": len(concrete) * len(abstract)}


def leastness_witness():
    def f(xs):
        return xs | {0}

    least, larger = {0}, {0, 1}
    require(f(set()) == least and f(least) == least, "least fixed point")
    require(f(larger) == larger and least < larger, "larger fixed point also accepted")
    return {"least_fixed_point": sorted(least), "other_fixed_point": sorted(larger)}


def interval_witness():
    modulus = 2 ** 32

    def signed(word):
        return word - modulus if word >= 2 ** 31 else word

    def join(left, right):
        return (min(signed(left[0]), signed(right[0])) % modulus,
                max(signed(left[1]), signed(right[1])) % modulus)

    def conc(interval):
        # Printed [l..u] :: [Word32], without signed interpretation.
        return range(interval[0], interval[1] + 1)

    left, right = (modulus - 1, modulus - 1), (0, 0)
    joined = join(left, right)
    require(list(conc(left)) == [modulus - 1] and list(conc(right)) == [0],
            "printed singleton concretizations")
    require(len(conc(joined)) == 0, "printed concretization loses both join operands")
    # Printed endpoint addition on p104 wraps endpoints independently.
    addition = ((2147483646 + 1) % modulus, (2147483647 + 1) % modulus)
    require(signed(addition[0]) > signed(addition[1]), "sum violates signed interval order")
    return {"signed_join": [-1, 0], "encoded_join": list(joined),
            "printed_concretization": list(conc(joined)),
            "overflow_sum_signed_endpoints": list(map(signed, addition))}


def integrality_witness():
    point = Fraction(1, 2)
    require(0 <= point <= 1 and point.denominator != 1, "fractional feasible point")
    return {"TU_constraints": "0 <= x <= 1", "fractional_feasible_point": str(point),
            "integral_vertices": [0, 1]}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--json", action="store_true", help="emit machine-readable evidence")
    args = parser.parse_args()
    findings = {"M1_LP_CHECKER": lp_witness(),
                "M2_TU_STATEMENT": integrality_witness(),
                "M3_FIXPOINT_EQUALITY": fixpoint_witness(),
                "M4_INTERVAL_REPRESENTATION": interval_witness(),
                "M5_LEASTNESS": leastness_witness()}
    if args.json:
        print(json.dumps({"scope": "finite mathematical witnesses; not analyzer validation",
                          "findings": findings}, indent=2))
    else:
        for name, evidence in findings.items():
            print(f"{name}: verified {json.dumps(evidence)}")
        print("All five manuscript witnesses verified with exact finite calculations.")


if __name__ == "__main__":
    main()
