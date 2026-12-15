"""POST HOC, written after run_world.txt was read. (1) secondary roles of the strong parties; (2) world-matched gets/pays prediction."""
import sys, re, collections; import numpy as np; from pathlib import Path
sys.path.insert(0, 'python/audits'); import oq390_world_label as w
m = w.m; G = {x: w.gets(x) for x in w.WHO}; T = {x: m.coded('table', x) for x in w.WHO}
F = {c: np.mean([G[x][c][0] for x in w.WHO]) for c in T['opus']}; N = {c: np.mean([G[x][c][1] for x in w.WHO]) for c in F}
SEC = re.compile(r'^narrative_ontology:stakeholder_secondary_role\(\s*[^,]+,\s*([^,]+),\s*(\w+)', re.M)
prim, sec = collections.Counter(), collections.Counter(); per = collections.defaultdict(collections.Counter)
for k, r, f, l, n, p, role, pw in m.rows():
    if (k, p) not in w.STRONG or sum(T[x][k, p, r] == m.TABLE['BINDS'] for x in w.WHO) < 2: continue
    s = dict(SEC.findall(Path(f'prolog/testsets_{l}/{k}__{r}.pl').read_text())).get(n, 'none'); prim[role] += 1; per[p][role + '+' + s] += 1
    if role == 'agenda_setter': sec[s] += 1
print('(1) six strong parties where coders said BINDS. primary role', dict(prim), '\n    secondary role of those recorded as agenda_setter', dict(sec)); [print('     ', p, dict(c.most_common())) for p, c in per.items()]
DEP = {('waitangi_sovereignty_allocation', 'rangatiratanga_reading'), ('eternal_marriage_covenant', 'immutable_commandment_reading')}
O = m.observed(m.FAM, lambda a, b: m.ROLE_D[a]); W = {c: (N[c] if (c[0], c[2]) in DEP else F[c]) for c in F}
print('(2) gets/pays r on neutral parties, all records')
for nm, X, o in (('as if every reading were followed', F, O), ('matched: the two departed readings use the not-followed answer', W, O), ('departed readings dropped', F, {c: v for c, v in O.items() if (c[0], c[2]) not in DEP})):
    a = m.vectors(X, o, m.ID, (0,)); print(f'    {nm:62s} r {m.q.corr(*a):+.3f} cells {len(a[0])}')
print('    the departed cells: party reading | followed, not-followed prediction | observed')
for c in sorted(F):
    if (c[0], c[2]) in DEP: print(f'      {c[1]:28s}{c[2]:32s} {F[c]:.2f} {N[c]:.2f} | {O[c][0]:.2f}  closer to', 'followed' if abs(O[c][0] - F[c]) < abs(O[c][0] - N[c]) else 'not followed')
