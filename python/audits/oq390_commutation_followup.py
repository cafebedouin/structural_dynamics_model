"""OQ-390 arm 2 follow-up (POST HOC): P2 interval repair, P4 base-rate check, and the maintainer seat's drop-vs-flip claim."""
import collections, sys
import numpy as np
sys.path.insert(0, 'python/audits'); import oq390_commutation as m, oq390_swap_algebra as q
b, mean = m.b, m.mean
def pairs(rows):
    g = collections.defaultdict(dict)
    for r in rows: g[r[:4]][r[4]] = r
    out = []
    for key, v in g.items():
        if len(v) >= 2:
            s = [b(r[6]) - b(r[5]) for r in v.values()]; d = [b(r[7]) - b(r[5]) for r in v.values()]; out.append((key[0], min(s) < 0 < max(s), min(d) < 0 < max(d)))
    return out
for st in ('all', 'clean'):
    P = {k: list(m.triples(v, st)) for k, v in q.M.items()}; R = sum(P.values(), [])
    W = pairs(R); f = lambda w: mean([x[1] for x in w]) - mean([x[2] for x in w]); hit = collections.Counter(x[0] for x in W if x[1]); ks = len({x[0] for x in W})
    kk = collections.defaultdict(list); [kk[x[0]].append(f([x])) for x in W]
    print(f'\n== {st}\nP2 repaired: excess {f(W):+.3f} CI {m.boot(W, f)} pairs {len(W)} contests {ks} | contests with any trade {len(hit)}, top {hit.most_common(4)} | each contest weighted equally {mean([mean(v) for v in kk.values()]):+.3f}')
    print('   per model', {k: (round(f(pairs(v)), 3), len(pairs(v)), len({x[0] for x in pairs(v)})) for k, v in P.items()}, '(excess, pairs, contests)')
    L = [r for r in R if b(r[5]) != 0]; fl = lambda rs: mean([m.flip(r[5], r[6]) for r in rs]) - mean([m.flip(r[5], r[7]) for r in rs])
    print('P4 among parties that are payer or beneficiary in reading 1:')
    for w in ('institutional', 'powerful', 'organized', 'moderate', 'powerless'):
        v = [r for r in L if r[5][1] == w]; base = mean([b(r[5]) != 0 for r in R if r[5][1] == w])
        if len(v) >= 30: print(f'   {w:14s} on ledger {base:.2f} | n {len(v):4d} contests {len({r[0] for r in v}):3d} flip excess {fl(v):+.3f} CI {m.boot(v, fl)}')
    g = lambda rs: fl([r for r in rs if r[5][1] == 'institutional']) - fl([r for r in rs if r[5][1] == 'powerless']); print('   institutional minus powerless', round(g(L), 3), m.boot(L, g))
    drop = lambda s, t: float((b(s) == 0) != (b(t) == 0)); D = lambda rs, fn, j: mean([fn(r[5], r[j]) for r in rs])
    dx = lambda rs: (D(rs, drop, 6) - D(rs, drop, 7)) - (D(rs, m.flip, 6) - D(rs, m.flip, 7))
    print(f'MAINTAINER drop vs flip: drop swap {D(R, drop, 6):.3f} redraw {D(R, drop, 7):.3f} | flip swap {D(R, m.flip, 6):.3f} redraw {D(R, m.flip, 7):.3f} | drop excess minus flip excess {dx(R):+.3f} CI {m.boot(R, dx)} per model', {k: round(dx(v), 3) for k, v in P.items()})
