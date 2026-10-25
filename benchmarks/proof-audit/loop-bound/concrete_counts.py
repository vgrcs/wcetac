#!/usr/bin/env python3
"""Concrete traversal oracle for the supplied loop-bound audit fixtures.

This is a deliberately small interpreter for their instruction subset, not an
ARM emulator or timing model. It executes singleton 32-bit values independently
of WCETAC's intervals, joins, iteration strategy and stopping predicates.
The fixed stack prologue reserves its frame; the final ldmfd returns to caller.
Saved caller values are irrelevant because the fixtures never read them.
Exact repetition of the complete interpreter state proves a deterministic
nonterminating cycle for this subset; reaching the step limit does not.
"""
import argparse
from collections import Counter
import json
from pathlib import Path
import re


class NonTerminatingTrace(RuntimeError):
    def __init__(self, first_step, edges):
        super().__init__("concrete fixture repeats an exact execution state")
        self.first_step = first_step
        self.cycle_steps = len(edges)
        self.cycle_counts = Counter(edges)


def concrete_counts(source):
    labels, instructions = {}, []
    for raw in source.splitlines():
        line = raw.split("@", 1)[0].strip()
        if not line:
            continue
        if line.endswith(":"):
            labels[line[:-1]] = len(instructions)
        elif not line.startswith("."):
            instructions.append(line)

    registers, memory = {"sp": 1024}, {}
    counts = Counter()
    pc, comparison = labels["main"], None
    seen, trace = {}, []

    def value(operand):
        operand = operand.strip()
        return int(operand[1:]) if operand.startswith("#") else registers[operand]

    def signed(word):
        word &= 0xffffffff
        return word - 0x100000000 if word >= 0x80000000 else word

    for step in range(10000):
        state = (pc, comparison, tuple(sorted(registers.items())),
                 tuple(sorted(memory.items())))
        if state in seen:
            first_step = seen[state]
            raise NonTerminatingTrace(first_step, trace[first_step:])
        seen[state] = step
        instruction = instructions[pc]
        opcode, operands = instruction.split(None, 1)
        target = pc + 1
        if opcode in ("mov", "moveq"):
            destination, operand = operands.split(",", 1)
            if opcode == "mov" or comparison == 0:
                registers[destination.strip()] = value(operand) & 0xffffffff
        elif opcode == "sub":
            destination, left, right = operands.split(",")
            registers[destination.strip()] = (value(left) - value(right)) & 0xffffffff
        elif opcode == "cmp":
            left, right = operands.split(",")
            a, b = signed(value(left)), signed(value(right))
            comparison = (a > b) - (a < b)
        elif opcode in ("b", "bgt"):
            if opcode == "b" or comparison == 1:
                target = labels[operands.strip()]
        elif opcode in ("ldr", "str"):
            match = re.fullmatch(r"(\w+),\s*\[(\w+),\s*#(-?\d+)\]", operands)
            if match is None:
                raise ValueError("unsupported memory operand: " + operands)
            register, base, offset = match.groups()
            address = (registers[base] + int(offset)) & 0xffffffff
            if opcode == "ldr":
                registers[register] = memory[address]
            else:
                memory[address] = registers[register]
        elif opcode == "stmfd":
            if operands.replace(" ", "") != "sp!,{fp,ip,lr,pc}":
                raise ValueError("unsupported stack prologue")
            registers["sp"] -= 16
        elif opcode == "ldmfd":
            if operands.replace(" ", "") != "sp,{fp,sp,pc}":
                raise ValueError("unsupported return")
            counts[(pc, -1)] += 1
            return counts
        else:
            raise ValueError("unsupported instruction: " + instruction)
        counts[(pc, target)] += 1
        trace.append((pc, target))
        pc = target
    raise RuntimeError("concrete fixture exceeded 10000 instruction steps")


def analysis_counts(log):
    section = log.split("\ncounts\n", 1)[1].split("\nnodes ", 1)[0]
    return {(int(a), int(b)): int(n) for a, b, n in
            re.findall(r"\(\((-?\d+),(-?\d+)\),(\d+) times\)", section)}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path)
    parser.add_argument("--analysis-log", type=Path)
    parser.add_argument("--expect-nontermination", action="store_true",
                        help="require an exact repeated state, not a step-limit timeout")
    arguments = parser.parse_args()
    if arguments.expect_nontermination and arguments.analysis_log:
        parser.error("--analysis-log compares finite total counts and cannot be combined "
                     "with --expect-nontermination")
    try:
        expected = concrete_counts(arguments.source.read_text())
    except NonTerminatingTrace as cycle:
        print(json.dumps({"source": arguments.source.name,
                          "termination": "exact_repeating_state",
                          "cycle_start_step": cycle.first_step,
                          "cycle_steps": cycle.cycle_steps,
                          "cycle_edge_counts": [{"edge": edge, "count": n}
                                                for edge, n in sorted(cycle.cycle_counts.items())]},
                         indent=2))
        return not arguments.expect_nontermination
    report = {"source": arguments.source.name,
              "concrete_counts": [{"edge": edge, "count": n}
                                  for edge, n in sorted(expected.items())]}
    if arguments.expect_nontermination:
        report["unexpected_termination"] = True
        print(json.dumps(report, indent=2))
        return True
    undercounts = []
    if arguments.analysis_log:
        actual = analysis_counts(arguments.analysis_log.read_text())
        undercounts = [{"edge": edge, "concrete": n,
                       "reported": actual.get(edge)}
                      for edge, n in sorted(expected.items())
                      if actual.get(edge, 0) < n]
        report["undercounts"] = undercounts
    print(json.dumps(report, indent=2))
    return bool(undercounts)


if __name__ == "__main__":
    raise SystemExit(main())
