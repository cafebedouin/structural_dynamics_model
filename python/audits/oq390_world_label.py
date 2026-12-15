"""OQ-390: does each story describe its reading FOLLOWED or DEPARTED from, and is being bound a different thing from paying?
Read-only across the seam. Frozen by ADDENDUM_world.md.   sheets | coverage (labels only, no role) | run
"""
import collections, hashlib, itertools, json, random, re, sys
import numpy as np
from pathlib import Path
sys.path.insert(0, 'python/audits'); import oq390_incidence_pilot as m
q = m.q; OUT = Path(q.AUD + 'world'); WHO = ['opus', 'sonnet', 'subq']
STRIP = re.compile(r'victim|beneficia|payer|\bpa(y|ys|id|ying)\b|\bbear(s|ing)?\b|\bborne\b|\bcosts?\b|benefit|extract|harm|advantag|gain|burden|suffer|profit|los(e|es|t|ing|s|ses)\b|stakeholder|agenda|capture|exclu', re.I)
LAB = ('FOLLOWED', 'DEPARTED', 'READING_ONLY', 'UNCLEAR'); GET = dict(GAINS=.25, PAYS=.85, NEITHER=.72)
STRONG = [('waitangi_sovereignty_allocation', 'courts_and_tribunal'), ('waitangi_sovereignty_allocation', 'crown'), ('eternal_marriage_covenant', 'church_leadership'),
          ('us_constitution_1787', 'courts'), ('competence_retention_exercise', 'regulators'), ('competence_retention_exercise', 'organizations_and_leaders')]

def records():
    v = []
    for k in m.P:
        for r in m.R[k]:
            for f, ls in m.FAM.items():
                for l in ls:
                    p = Path(f'json_{l}/{k}__{r}.json')
                    if p.exists() and Path(f'prolog/testsets_{l}/{k}__{r}.pl').exists():
                        t = ' '.join(json.loads(p.read_text())['commentary']['narrative_context'].split())
                        v.append((k, r, f, l, ' '.join(s for s in re.split(r'(?<=[.!?;])\s+', t) if not STRIP.search(s))))
    random.Random(263).shuffle(v); return v      # position = record number; the sheet never names the model

ASK_L = ('Each record below is an excerpt from a story about an arrangement, written under one READING of a disputed commitment. Sentences were removed, so some excerpts are short.\n'
 'Decide which world the excerpt DESCRIBES, only from what it says about how things are actually run. Do not judge who is better or worse off, and do not judge whether the reading is right.\n'
 '  FOLLOWED      the arrangement described runs the way the reading says it should\n  DEPARTED      the arrangement described runs contrary to the reading, or the reading is not honoured in it\n'
 '  READING_ONLY  the excerpt only states or explains the reading; no arrangement is described as running one way or the other\n  UNCLEAR       mixed, or not enough text\n'
 'Judge from the text alone. Reply with ONLY tab-separated lines, one per record, no header:\nnumber<TAB>LABEL<TAB>up to 12 words quoted exactly from the excerpt that decided it (or - if none)\n')
ASK_G = (m.HEAD.replace('Judge each reading as if it were the rule actually in force.\n', '') + 'For every party and every reading give TWO answers to: WHAT DO YOU GET OR PAY?\n'
 '  first, in a world where this reading is FOLLOWED\n  second, in a world where this reading is NOT followed and things run contrary to it\nEach answer is exactly one of:\n'
 '  GAINS    the party comes out ahead\n  PAYS     the party bears a cost or loses something\n  NEITHER  no real gain or cost\n'
 'This is not about whether the party is obliged or in charge, only about what it gets or pays.\n'
 '\nJudge only from the text here and general knowledge. Do not open other files or search. Reply with ONLY tab-separated lines, no header, one per party and reading:\ncontest<TAB>party<TAB>reading<TAB>FOLLOWED_ANSWER<TAB>NOT_FOLLOWED_ANSWER\n')
def sheets():
    V = records(); parts = [V[:95], V[95:190], V[190:]]; n = 0
    for i, part in enumerate(parts):
        s = ''
        for k, r, f, l, t in part:
            s += f"\n### {n}\nreading: {q.seeds[f'{k}__{r}']['human_readable']}\nexcerpt: {t or '(nothing left)'}\n"; n += 1
        (OUT / f'records_{i}.txt').write_text(s)
    (OUT / 'prompt_label.txt').write_text(ASK_L)
    body = (m.OUT / 'prompt_table.txt').read_text(); (OUT / 'prompt_gets.txt').write_text(ASK_G + body[body.index('\n## contest'):])
    w = [len(v[4].split()) for v in V]; print('records', n, 'words kept: median', int(np.median(w)), 'empty', sum(x == 0 for x in w), 'under 20', sum(x < 20 for x in w), 'total', sum(w))

def labels(w):
    d = {}
    for line in (OUT / f'label_{w}.tsv').read_text().splitlines():
        t = line.split('\t'); assert t[1] in LAB and int(t[0]) not in d, t; d[int(t[0])] = (t[1], t[2] if len(t) > 2 else '-')
    assert set(d) == set(range(len(records()))), (w, len(d)); return d
def kappa(a, b):
    po = np.mean([x == y for x, y in zip(a, b)]); ca, cb = collections.Counter(a), collections.Counter(b); pe = sum(ca[x] * cb[x] for x in LAB) / len(a) ** 2; return round((po - pe) / (1 - pe), 2)
def consensus():
    L = {w: labels(w) for w in WHO}; return L, [next((a for a, n in collections.Counter(L[w][i][0] for w in WHO).items() if n >= 2), 'SPLIT') for i in range(len(records()))]
def coverage():
    V = records(); L, C = consensus(); print('counts', {w: dict(collections.Counter(x[0] for x in L[w].values())) for w in WHO}, 'consensus', dict(collections.Counter(C)))
    print('kappa', {(a, b): kappa([L[a][i][0] for i in range(len(V))], [L[b][i][0] for i in range(len(V))]) for a, b in itertools.combinations(WHO, 2)})
    nm = lambda s: re.sub(r'\W+', ' ', s).lower().strip()
    for w in WHO: h = [nm(x[1]) in nm(V[i][4]) for i, x in L[w].items() if x[1].strip() != '-']; print('quotes found in the excerpt', w, sum(h), 'of', len(h))
    g = collections.defaultdict(collections.Counter); [g[v[0], v[1]].update([c]) for v, c in zip(V, C)]
    for c in sorted(g): print(f'  {c[0][:22]:22s} {c[1]:32s}', dict(g[c]))
    print('mixed cells (>=3 FOLLOWED and >=3 DEPARTED):', [c[1] for c in g if min(g[c]['FOLLOWED'], g[c]['DEPARTED']) >= 3])
    f = collections.defaultdict(collections.Counter); [f[v[2]].update([c]) for v, c in zip(V, C)]; print('by family', {k: dict(v) for k, v in f.items()})

def gets(w):
    d = {}
    for line in (OUT / f'gets_{w}.tsv').read_text().splitlines():
        t = [x.strip() for x in line.split('\t')]; assert tuple(t[:3]) not in d; d[tuple(t[:3])] = (GET[t[3]], GET[t[4]])
    assert set(d) == {(k, p[0], r) for k in m.P for p in m.P[k] for r in m.R[k]}, w; return d

def run():
    V = records(); _, C = consensus(); world = {(v[0], v[1], v[3]): c for v, c in zip(V, C)}; Gx = {w: gets(w) for w in WHO}; T = {w: m.coded('table', w) for w in WHO}
    cells = list(T['opus']); F = {c: np.mean([Gx[w][c][0] for w in WHO]) for c in cells}; N = {c: np.mean([Gx[w][c][1] for w in WHO]) for c in cells}; TT = {c: np.mean([T[w][c] for w in WHO]) for c in cells}
    R = collections.defaultdict(list)                                           # (contest, reading, leg) -> [(party, role number)], one mean per party per record
    for k, r, f, l, n, p, role, w in m.rows():
        if p: R[k, r, l].append((p, m.ROLE_D[role]))
    R = {c: {p: np.mean([x for a, x in v if a == p]) for p in {a for a, _ in v}} for c, v in R.items()}; fam = {l: f for f, ls in m.FAM.items() for l in ls}
    print('A. BOUND BUT NOT PAYING? strong parties, cells where >=2 coders said BINDS')
    binds = [c for c in cells if sum(T[w][c] == m.TABLE['BINDS'] for w in WHO) >= 2]
    for lab in ('FOLLOWED', 'DEPARTED', 'READING_ONLY', 'SPLIT', 'UNCLEAR'):
        for nm, S in (('strong six', lambda c: c[:2] in STRONG), ('all others', lambda c: c[:2] not in STRONG)):
            v = [(c, x[c[1]]) for c in binds if S(c) for (k, r, l), x in R.items() if (k, r) == (c[0], c[2]) and world.get((k, r, l)) == lab and c[1] in x]
            if v: print(f'   {lab:13s}{nm:11s} records {len(v):3d} parties {len({c[:2] for c, _ in v})} mean role number {np.mean([x for _, x in v]):.2f}', {c[1][:14] + "/" + c[2][:10]: (round(float(np.mean([y for d, y in v if d == c])), 2), sum(d == c for d, _ in v)) for c in sorted({c for c, _ in v})} if S(binds[0]) is not None and nm == 'strong six' else '')
    print('B. CROSSOVER: within a contest, reading and party, do FOLLOWED and DEPARTED stories differ the way blind coders predicted?')
    keys = sorted({(k, r) for k, r, _ in world}); legs = {c: [l for (k, r, l) in world if (k, r) == c] for c in keys}
    def cross(wd):
        s = []
        for c in cells:
            if c[0::2] not in legs or abs(F[c] - N[c]) < .2: continue
            a = [R[c[0], c[2], l][c[1]] for l in legs[c[0], c[2]] if wd[c[0], c[2], l] == 'FOLLOWED' and c[1] in R.get((c[0], c[2], l), {})]; b = [R[c[0], c[2], l][c[1]] for l in legs[c[0], c[2]] if wd[c[0], c[2], l] == 'DEPARTED' and c[1] in R.get((c[0], c[2], l), {})]
            if len(a) >= 2 and len(b) >= 2: s.append((np.sign(F[c] - N[c]) * (np.mean(a) - np.mean(b)), c, round(float(np.mean(a)), 2), round(float(np.mean(b)), 2), len(a), len(b)))
        return s
    S = cross(world); rng = np.random.default_rng(263)
    if len(S) < 4: print('   cells', len(S), 'UNANSWERABLE')
    else:
        o = np.mean([x[0] for x in S]); nul = []
        for _ in range(5000):
            wd = {}
            for c in keys: wd.update({(*c, l): world[(*c, x)] for l, x in zip(legs[c], rng.permutation(legs[c]))})
            z = cross(wd); nul.append(np.mean([x[0] for x in z]) if z else 0)
        print(f'   cells {len(S)} in {len({(x[1][0], x[1][2]) for x in S})} readings; mean signed difference {o:+.3f}  null95 {np.quantile(nul, .95):+.3f}  p {np.mean(np.array(nul) >= o):.4f}')
        for x in sorted(S, key=lambda t: -t[0]): print(f'      {x[0]:+.2f}', *x[1], f'FOLLOWED {x[2]} (n {x[4]}) DEPARTED {x[3]} (n {x[5]}) predicted {F[x[1]]:.2f} vs {N[x[1]]:.2f}')
    print('C. TWO COORDINATES? neutral parties; each predictor with the other partialled out; null = exact re-labelling of readings')
    for lab, keep in (('FOLLOWED records', {'FOLLOWED'}), ('all records', {'FOLLOWED', 'DEPARTED', 'READING_ONLY', 'SPLIT', 'UNCLEAR'})):
        g = collections.defaultdict(lambda: collections.defaultdict(list))
        for (k, r, l), x in R.items():
            if world.get((k, r, l)) in keep: [g[k, p, r][fam[l]].append(y) for p, y in x.items()]
        O = {c: (float(np.mean([np.mean(v) for v in d.values()])), len(d)) for c, d in g.items()}
        def part(X, Z, perm):
            x, y = m.vectors(X, O, perm, (0,)); z, _ = m.vectors(Z, O, m.ID, (0,)); res = lambda a: a - z * (a @ z) / (z @ z); return q.corr(res(x), res(y))
        P6 = [dict(zip(m.P, s)) for s in itertools.product(list(itertools.permutations(range(3))), repeat=5)]; n = len(m.vectors(TT, O, m.ID, (0,))[0]); print(f'   {lab}: cells {n}')
        if n < 30: print('   too few'); continue
        for nm, X, Z in (('gets/pays (followed)', F, TT), ('does to you', TT, F)): print(f'      {nm:22s} r {m.stat(X, O, (0,))[0]:+.3f} null95 {m.stat(X, O, (0,))[1]:+.3f} | other partialled out {part(X, Z, m.ID):+.3f} null95 {np.quantile([part(X, Z, p) for p in P6], .95):+.3f}')
        x, y = m.vectors(TT, O, m.ID, (0,)); w, _ = m.vectors(F, O, m.ID, (0,)); print('      correlation between the two predictors', round(q.corr(x, w), 3))
    print('D. descriptive: BINDS cells by what coders said the party gets when the reading is followed:', dict(collections.Counter(next((a for a, n in collections.Counter({v: k for k, v in GET.items()}[Gx[w][c][0]] for w in WHO).items() if n >= 2), 'SPLIT') for c in binds)))
if __name__ == '__main__': {'sheets': sheets, 'coverage': coverage, 'run': run}[sys.argv[1]]()
