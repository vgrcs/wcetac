#!/usr/bin/env python3
# SPDX-License-Identifier: BSD-3-Clause
"""Untrusted GLPK template solver; integer coefficients restricted to 0..2.
Input: variable count, objective, then RHS followed by index:coefficient.
Output is a proposal, never a semantic verdict.
"""
import ctypes as c
import ctypes.util
import sys
import signal


def solve(path):
    with open(path, encoding='ascii') as source:
        lines = source.read().splitlines()
    n = int(lines[0])
    objective = list(map(int, lines[1].split()))
    assert 0 < n <= 4096 and len(objective) == n
    rows = []
    for line in lines[2:]:
        rhs, *terms = line.split()
        rows.append((int(rhs), [tuple(map(int, t.split(':'))) for t in terms]))
    assert 0 < len(rows) <= 16384
    lib = c.CDLL(ctypes.util.find_library('glpk') or 'libglpk.so.40')
    def bind(name, result, *args):
        fn = getattr(lib, name)
        fn.restype, fn.argtypes = result, list(args)
        return fn
    ptr, integer, real = c.c_void_p, c.c_int, c.c_double
    bind('glp_term_out', integer, integer)(0)
    p = bind('glp_create_prob', ptr)()
    try:
        bind('glp_add_cols', integer, ptr, integer)(p, n)
        for i, value in enumerate(objective, 1):
            bind('glp_set_col_bnds', None, ptr, integer, integer, real, real)(p, i, 4, 0, 2)
            bind('glp_set_col_kind', None, ptr, integer, integer)(p, i, 2)
            bind('glp_set_obj_coef', None, ptr, integer, real)(p, i, float(value))
        bind('glp_add_rows', integer, ptr, integer)(p, len(rows))
        for i, (rhs, terms) in enumerate(rows, 1):
            merged = {}
            for index, value in terms:
                assert 0 <= index < n
                merged[index] = merged.get(index, 0) + value
            entries = [(j, v) for j, v in merged.items() if v]
            indices = (integer * (len(entries)+1))(0, *(j+1 for j, _ in entries))
            values = (real * (len(entries)+1))(0, *(float(v) for _, v in entries))
            bind('glp_set_row_bnds', None, ptr, integer, integer, real, real)(p, i, 5, float(rhs), float(rhs))
            bind('glp_set_mat_row', None, ptr, integer, integer, c.POINTER(integer), c.POINTER(real))(
                p, i, len(entries), indices, values)
        if bind('glp_simplex', integer, ptr, ptr)(p, None) != 0:
            return None
        if bind('glp_intopt', integer, ptr, ptr)(p, None) != 0:
            return None
        if bind('glp_mip_status', integer, ptr)(p) not in (2, 5):
            return None
        get = bind('glp_mip_col_val', real, ptr, integer)
        proposal = [round(get(p, i)) for i in range(1, n+1)]
        if not all(0 <= v <= 2 for v in proposal):
            return None
        if not all(sum(proposal[j]*v for j, v in terms) == rhs for rhs, terms in rows):
            return None
        return proposal
    finally:
        bind('glp_delete_prob', None, ptr)(p)


if __name__ == '__main__':
    signal.alarm(10)
    try:
        result = solve(sys.argv[1])
        print('Unknown' if result is None else ' '.join(map(str, result)))
    except (OSError, ValueError, AssertionError, OverflowError):
        print('Unknown')
