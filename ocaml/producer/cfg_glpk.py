#!/usr/bin/env python3
"""Untrusted GLPK witness proposer. Integer flow graph in; rational witnesses out.
The independent extracted checker is authoritative, including numerical recovery.
"""
import ctypes as C
import ctypes.util
from fractions import Fraction
import math
import sys


def solve(tokens):
    it = iter(map(int, tokens.split()))
    n, entry, exit_, m = (next(it) for _ in range(4))
    edges = [tuple(next(it) for _ in range(4)) for _ in range(m)]
    if list(it) or not (0 <= entry < n and 0 <= exit_ < n and entry != exit_):
        raise ValueError('invalid graph')
    if n <= 0 or m <= 0 or max(n, m) >= 2**31:
        raise ValueError('unsupported GLPK dimensions')
    for s, t, cap, cost in edges:
        if not (0 <= s < n and 0 <= t < n and 0 <= cap <= 2**53 and 0 <= cost <= 2**53):
            raise ValueError('graph outside exact GLPK input range')
    lib = C.CDLL(ctypes.util.find_library('glpk') or 'libglpk.so.40')
    def bind(name, restype, *args):
        fn = getattr(lib, name); fn.restype = restype; fn.argtypes = list(args); return fn
    ptr, integer, real = C.c_void_p, C.c_int, C.c_double
    create = bind('glp_create_prob', ptr)
    delete = bind('glp_delete_prob', None, ptr)
    bind('glp_term_out', integer, integer)(0)
    prob = create()
    if not prob: raise MemoryError('GLPK allocation')
    try:
        bind('glp_set_obj_dir', None, ptr, integer)(prob, 2)  # maximize
        bind('glp_add_rows', integer, ptr, integer)(prob, n)
        bind('glp_add_cols', integer, ptr, integer)(prob, m)
        row = bind('glp_set_row_bnds', None, ptr, integer, integer, real, real)
        col = bind('glp_set_col_bnds', None, ptr, integer, integer, real, real)
        obj = bind('glp_set_obj_coef', None, ptr, integer, real)
        for v in range(n):
            supply = int(v == entry)-int(v == exit_)
            row(prob, v+1, 5, supply, supply)
        ia, ja, ar = [0], [0], [0.0]
        for i, (s,t,cap,cost) in enumerate(edges, 1):
            col(prob, i, 5 if cap == 0 else 4, 0, cap)
            obj(prob, i, cost)
            if s != t:
                ia.extend([s+1,t+1]); ja.extend([i,i]); ar.extend([1.,-1.])
        size=len(ia)
        bind('glp_load_matrix', None, ptr, integer, C.POINTER(integer), C.POINTER(integer), C.POINTER(real))(
            prob,size-1,(integer*size)(*ia),(integer*size)(*ja),(real*size)(*ar))
        if bind('glp_simplex', integer, ptr, ptr)(prob,None) != 0:
            raise ValueError('GLPK simplex failed')
        if bind('glp_exact', integer, ptr, ptr)(prob,None) != 0:
            raise ValueError('GLPK exact refinement failed')
        if bind('glp_get_status', integer, ptr)(prob) != 5:
            raise ValueError('GLPK did not return an optimal witness')
        def recover(x):
            if not math.isfinite(x): raise ValueError('nonfinite GLPK output')
            # Proposal only: the consumer checks every recovered number exactly.
            nearest=round(x)
            return Fraction(nearest) if abs(x-nearest)<1e-7 else Fraction(str(x))
        primal_fn=bind('glp_get_col_prim',real,ptr,integer)
        dual_fn=bind('glp_get_row_dual',real,ptr,integer)
        x=[recover(primal_fn(prob,i+1)) for i in range(m)]
        p=[recover(dual_fn(prob,v+1)) for v in range(n)]
        residual=[Fraction(cost)-p[s]+p[t] for s,t,_,cost in edges]
        lower=[max(Fraction(0),-r) for r in residual]
        upper=[max(Fraction(0),r) for r in residual]
        claim=sum((v*e[3] for v,e in zip(x,edges)), Fraction(0))
        values=x+p+lower+upper+[claim]
        return ' '.join(f'{v.numerator} {v.denominator}' for v in values)+'\n'
    finally:
        delete(prob)

if __name__ == '__main__':
    try:
        with open(sys.argv[1]) as f: data=f.read()
        result=solve(data)
        with open(sys.argv[2], 'w') as f: f.write(result)
    except (ValueError, OSError, IndexError, StopIteration, MemoryError) as e:
        sys.exit('UNKNOWN: '+str(e))
