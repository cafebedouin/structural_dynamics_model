"""POST HOC, written after run_incidence.txt was read. Does being BOUND cost a party more when it is weak? And where are the biggest misses?"""
import sys, collections; import numpy as np
sys.path.insert(0, 'python/audits'); import oq390_incidence_pilot as m
who = ['opus', 'sonnet', 'subq']; T = {w: m.coded('table', w) for w in who}; inv = {v: k for k, v in m.TABLE.items()}
O = m.observed(m.FAM, lambda r, w: m.ROLE_D[r]); W = m.observed(m.FAM, lambda r, w: float(w in ('institutional', 'powerful')))
maj = lambda c: next((a for a, n in collections.Counter(inv[T[w][c]] for w in who).items() if n >= 2), 'SPLIT')
strong = {}
for k in m.P:
    for p in m.P[k]: strong[k, p[0]] = np.mean([W[k, p[0], r][0] for r in m.R[k] if (k, p[0], r) in W])   # party-level, so it cannot track the reading
ok = [c for c in T['opus'] if O.get(c, (0, 0))[1] >= 2]
print('observed role number (0.12 runs it ... 0.90 shut out), by majority answer and by whether the party is usually authored as strong')
for a in ('BINDS', 'DECIDES', 'CREATES', 'UNTOUCHED', 'SPLIT'):
    for nm, f in (('strong', lambda s: s >= .5), ('weak', lambda s: s < .5)):
        v = [O[c][0] for c in ok if maj(c) == a and f(strong[c[:2]])]
        print(f'  {a:10s}{nm:7s} n {len(v):2d}  mean {np.mean(v) if v else float("nan"):.2f}')
print('\nsame party, its BINDS readings minus its other readings (positive = being bound goes with paying)')
g = collections.defaultdict(lambda: ([], []))
for c in ok: g[c[:2]][maj(c) != 'BINDS'].append(O[c][0])
D = {p: np.mean(b) - np.mean(o) for p, (b, o) in g.items() if b and o}
for nm, f in (('strong', lambda s: s >= .5), ('weak', lambda s: s < .5)):
    v = {p: round(d, 2) for p, d in D.items() if f(strong[p])}; print(' ', nm, 'parties', len(v), 'mean', round(np.mean(list(v.values())), 2)); [print('     ', f'{d:+.2f}', *p, f'strong {strong[p]:.2f}') for p, d in sorted(v.items(), key=lambda t: t[1])]
print('\nparties strong share', {p[1]: round(float(s), 2) for p, s in strong.items()})
