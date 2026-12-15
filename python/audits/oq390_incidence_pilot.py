"""OQ-390 incidence pilot: does "what does this commitment do to you?" predict which parties change role when the reading changes?
Read-only across the observer/committer seam. Frozen by ADDENDUM_incidence.md. Run from repo root.
  coverage (names only, never a role) | sheet (coder prompts) | run
"""
import collections, hashlib, itertools, json, re, sys
import numpy as np
from pathlib import Path
sys.path.insert(0, 'python/audits'); import oq390_swap_algebra as q
OUT = Path(q.AUD + 'incidence')
FAM = {'flash': 'flash flash2 flash3 flash_think flash_think2', 'haiku': 'haiku haiku2 haiku3', 'sonnet': 'sonnet sonnet2 sonnet3',
       'stealth': 'stealth stealth2 stealth3', 'kimi': 'kimi kimi2', 'nemotron': 'nemotron nemotron_think', 'subq': 'subq'}
FAM = {f: v.split() for f, v in FAM.items()}
ROLE_D = dict(agenda_setter=.12, beneficiary=.25, payer=.85, excluded=.90, observer=.72)          # config.pl stakeholder_role_d_*
POWER_D = dict(powerless=1.0, moderate=.6459, powerful=.4804, organized=.3990, institutional=0.0, analytical=.7250)  # config.pl canonical_d_*
TABLE = dict(DECIDES=.12, CREATES=.25, UNTOUCHED=.72, BINDS=.85)                                   # answer -> the role it most resembles
# contest -> ordered (party, description, partisan?, regex on the NAME); first match wins; unmatched names are dropped and counted
P = {
 'eternal_marriage_covenant': [
  ('dissenters', 'believers who break with the church leadership over plural marriage', 1, r'fundamentalist|dissent|dissident|hardliner|apostate|schism|prior_revelation'),
  ('federal_government', 'the United States federal government', 0, r'federal_(gov|auth|law|pros|off)|^federal|united_states|secular_gov'),
  ('plural_families', 'people already living in plural marriages, wives and children included', 0, r'wives|women|child|famil|household|polygam|plural'),
  ('church_leadership', 'the leadership of the church', 0, r'leader|church_institution|prophet|hierarch|priesthood|apostle|institutional|patriarch'),
  ('ordinary_members', 'ordinary members of the church', 0, r'member|mainstream|faithful|monogam')],
 'waitangi_sovereignty_allocation': [
  ('courts_and_tribunal', 'the courts and the Waitangi Tribunal', 0, r'tribunal|judicia|court'),
  ('maori_outside_settlements', 'Maori without a recognised or settled claim, such as urban Maori', 0, r'urban|affiliated|unrecognized|without|outside|unsettled|non_settled|awaiting|non_signatory|excluded'),
  ('settlers_and_public', 'settlers, their descendants and the non-Maori public', 0, r'settler_(pop|land|cit|col|soc|desc|maj|elec|cons)|settlers|pakeha|non_maori|taxpayer|public|landholder|purchaser'),
  ('crown', 'the Crown: executive, parliament and government', 0, r'crown|parliament|government|administration|settler_(state|inst)'),
  ('iwi_and_hapu', 'iwi and hapu', 0, r'maori|iwi|hapu|rangatira|taonga|kingitanga|whenua')],
 'us_constitution_1787': [
  ('rights_claimants', 'people claiming rights the 1787 text does not name, or left out of its political community', 0, r'(?<!states_)rights_(claim|advoc)|unenumerated|marginali|minorit|excluded|disenfranch|claimants|seeking_(modern|doct)|equality'),
  ('originalist_movement', 'the originalist and textualist movement', 1, r'originalis|textualis|textual_|literalis|conservative|federalist_society'),
  ('living_movement', 'advocates of an evolving constitution', 1, r'living|progressive|evolving|activist'),
  ('courts', 'the federal courts and judges', 0, r'judicia|judge|justice|court|jurist'),
  ('states', 'state governments and defenders of state authority', 0, r'^states?_|states_rights|federalis|small_state'),
  ('legislatures_and_majorities', 'elected legislatures and the voting majority behind them', 0, r'legislat|majorit|congress|electorate|elected|voter|amendment'),
  ('scholars', 'legal scholars and historians', 0, r'scholar|histor|academ|theor|professor')],
 'quantum_formalism': [
  ('many_worlds_camp', 'physicists who hold the many-worlds interpretation', 1, r'many_worlds|everett|mwi'),
  ('pilot_wave_camp', 'physicists who hold the pilot-wave interpretation', 1, r'pilot_wave|bohm|hidden_variable'),
  ('copenhagen_camp', 'physicists who hold the Copenhagen interpretation, the long-standing default', 1, r'copenhagen|orthodox|mainstream'),
  ('determinists_and_realists', 'physicists who want determinism or a definite reality', 1, r'determinis|realis'),
  ('students', 'students of physics', 0, r'student|junior|early_career'),
  ('experimenters', 'experimental physicists', 0, r'experiment'),
  ('teachers_and_funders', 'textbook authors, curriculum setters, funders and journals', 0, r'textbook|pedagog|funding|curricul|journal|gatekeep|academy'),
  ('philosophers', 'philosophers of physics and of science', 0, r'philosoph'),
  ('quantum_technologists', 'researchers in quantum information, computing, decoherence and cosmology', 0, r'quantum_(info|comp|cosm)|decoher')],
 'competence_retention_exercise': [
  ('trainers_and_simulator_makers', 'companies and departments that supply simulators and training', 0, r'vendor|manufactur|training_(infra|prov|ind|dep|dir|sim)|simulat\w*_(dev|des|prov|main|curr|ind|tech|infra|inst)|safety_training'),
  ('investigators', 'accident and incident investigators', 0, r'investigat'),
  ('regulators', 'safety regulators and certifiers', 0, r'regulator|regulatory|certif|licens|oversight'),
  ('public', 'the public exposed to a disaster, victims included', 0, r'public|communities|victim|passenger|surviv|bereaved'),
  ('frontline_operators', 'frontline operators who must perform in an emergency', 0, r'frontline|front_line|line_operator|crew|workforce|reporter|reporting_|veteran|junior|practitioner'),
  ('safety_researchers', 'safety engineers and researchers', 0, r'research|engineer|scien'),
  ('organizations_and_leaders', 'the operating organizations and their leaders', 0, r'organi[sz]ation|leadership|management|hro|executive|managers')]}
R = {k: sorted(s['reading_id'] for s in q.seeds.values() if s['kernel_id'] == k) for k in P}
PAT = re.compile(r'^narrative_ontology:constraint_stakeholder\(\s*[^,]+,\s*([^,]+),\s*(\w+),\s*(\w+),', re.M)

def rows():
    for k in P:
        for r in R[k]:
            for f, ls in FAM.items():
                for l in ls:
                    p = Path(f'prolog/testsets_{l}/{k}__{r}.pl')
                    if not p.exists(): continue
                    for n, role, w in PAT.findall(p.read_text()):
                        yield k, r, f, l, n.strip(), next((x[0] for x in P[k] if re.search(x[3], n)), None), role, w

def coverage():
    c, drop = collections.Counter(), collections.defaultdict(collections.Counter); fam = collections.defaultdict(set)
    for k, r, f, l, n, p, _, _ in rows():
        if p: c[k, p, r] += 1; fam[k, p, r].add(f)
        else: drop[k][n] += 1
    for k in P:
        print('\n', k, R[k])
        for p, *_ in P[k]: print(f'   {p:32s} names', [c[k, p, r] for r in R[k]], 'model families', [len(fam[k, p, r]) for r in R[k]])
        print('   dropped', sum(drop[k].values()), ' '.join(drop[k]))

HEAD = 'You are given five contests. In each, several readings dispute ONE commitment and share the ground listed. Judge each reading as if it were the rule actually in force.\n'
ASK = {'table': 'For every party and every reading answer one question: WHAT DOES THIS COMMITMENT DO TO YOU? Choose exactly one:\n'
  '  BINDS      it obliges, limits or overrides the party\n  DECIDES    it puts the decision in the party\'s hands\n'
  '  CREATES    the party\'s position or standing exists because of this commitment\n  UNTOUCHED  it changes nothing for the party\n',
 'gut': 'For every party and every reading, guess which role the party plays in an account of the arrangement that reading sets up. Choose exactly one:\n'
  '  agenda_setter  beneficiary  payer  excluded  observer\n'}
TAIL = '\nJudge only from the text here and general knowledge. Do not open files or search. Reply with ONLY tab-separated lines, no header, no comment, one per party and reading:\ncontest<TAB>party<TAB>reading<TAB>ANSWER\n'
def sheet():
    G = json.loads((OUT / 'shared_ground.json').read_text())
    for a, t in ASK.items():
        s = HEAD + t + TAIL
        for k in P:
            s += f'\n## contest: {k}\nShared ground (held fixed):\n' + ''.join(f'- {g}\n' for g in G[k]) + 'Readings:\n' + ''.join(f"- {r}: {q.seeds[f'{k}__{r}']['human_readable']}\n" for r in R[k])
            s += 'Parties:\n' + ''.join(f'- {p}: {d}\n' for p, d, *_ in P[k])
        (OUT / f'prompt_{a}.txt').write_text(s)
    print('cells', sum(len(P[k]) * len(R[k]) for k in P))

def coded(arm, who):
    V = TABLE if arm == 'table' else ROLE_D; d = {}
    for line in (OUT / f'{arm}_{who}.tsv').read_text().splitlines():
        t = [x.strip() for x in line.split('\t')]
        if len(t) == 4 and t[0] in P: assert (t[0], t[1], t[2]) not in d, t; d[t[0], t[1], t[2]] = V[t[3]]
    want = {(k, p[0], r) for k in P for p in P[k] for r in R[k]}; assert set(d) == want, (who, arm, want ^ set(d)); return d

def observed(fams, val):
    """(contest, party, reading) -> mean over model families of the mean over that family's records."""
    g = collections.defaultdict(lambda: collections.defaultdict(list))
    for k, r, f, l, n, p, role, w in rows():
        if p and f in fams: g[k, p, r][f].append(val(role, w))
    return {c: (float(np.mean([np.mean(v) for v in d.values()])), len(d)) for c, d in g.items()}

def vectors(X, O, perm, part):
    """Within-party displacement over readings. perm[k] re-labels which reading each PREDICTION belongs to."""
    x, y = [], []
    for k in P:
        for p, _, partisan, _ in P[k]:
            if partisan not in part: continue
            rs = [i for i, r in enumerate(R[k]) if O.get((k, p, r), (0, 0))[1] >= 2]
            if len(rs) < 2: continue
            u = np.array([X[k, p, R[k][perm[k][i]]] for i in rs]); v = np.array([O[k, p, R[k][i]][0] for i in rs]); x += list(u - u.mean()); y += list(v - v.mean())
    return np.array(x), np.array(y)
ID = {k: (0, 1, 2) for k in P}
def stat(X, O, part, contests=None):
    r = q.corr(*vectors(X, O, ID, part)); S3 = list(itertools.permutations(range(3)))
    nul = [q.corr(*vectors(X, O, dict(zip(P, s)), part)) for s in itertools.product(S3, repeat=len(P))]   # exact: 6^5
    return r, float(np.quantile(nul, .95)), float(np.mean(np.array(nul) >= r - 1e-12))

def run():
    O = observed(FAM, lambda role, w: ROLE_D[role]); W = {c: v[0] for c, v in observed(FAM, lambda role, w: POWER_D[w]).items()}
    who = ['opus', 'sonnet', 'subq']; T = {w: coded('table', w) for w in who}; Gt = {w: coded('gut', w) for w in who}
    avg = lambda D: {c: float(np.mean([D[w][c] for w in who])) for c in D[who[0]]}
    W = {c: W.get(c, 0.0) for c in avg(T)}
    for part, nm in (((0,), 'NEUTRAL PARTIES (primary)'), ((1,), 'partisans'), ((0, 1), 'all')):
        x, y = vectors(avg(T), O, ID, part); print(f'\n=== {nm}: cells {len(x)}  sd of observed displacement {y.std():.3f}')
        print('ceiling (one half of the model families predicting the other):', ceiling(part))
        for lab, X in [('TABLE consensus', avg(T))] + [(f'  table {w}', T[w]) for w in who] + [('GUT consensus', avg(Gt))] + [(f'  gut {w}', Gt[w]) for w in who] + [('POWER level', W), ('hash [-ctrl]', {c: float(int(hashlib.md5('|'.join(c).encode()).hexdigest(), 16) % 4) for c in avg(T)})]:
            print(f'{lab:18s} r {"%+.3f  null95 %+.3f  p %.4f" % stat(X, O, part)}')
        z = np.array(vectors(W, O, ID, part)[0]); res = lambda a: a - z * (a @ z) / (z @ z); print('TABLE with power partialled out r', round(q.corr(res(x), res(y)), 3))
        g = vectors(avg(Gt), O, ID, part)[0]; res2 = lambda a: a - g * (a @ g) / (g @ g); print('TABLE with gut partialled out r', round(q.corr(res2(x), res2(y)), 3))
    print('\nagreement between coders (share of cells with the same answer):', {(a, b, arm): round(np.mean([D[a][c] == D[b][c] for c in D[a]]), 2) for arm, D in (('table', T), ('gut', Gt)) for a, b in itertools.combinations(who, 2)})
    A = avg(T); print('\nper contest r (neutral), table:')
    for k in P:
        v = [(A[k, p[0], r], O[k, p[0], r][0], p[0]) for p in P[k] if not p[2] for r in R[k] if O.get((k, p[0], r), (0, 0))[1] >= 2]
        by = collections.defaultdict(list); [by[t[2]].append(t[:2]) for t in v]; d = np.vstack([np.array(b) - np.mean(b, 0) for b in by.values() if len(b) > 1]); print(f'  {k:34s} {q.corr(d[:, 0], d[:, 1]):+.3f} cells {len(d)}')
    print('\nALL CELLS  contest party reading | table gut observed families | answers')
    inv = {v: k for k, v in TABLE.items()}; Gc = avg(Gt)
    for c in sorted(A): print(f'{c[0][:14]:14s} {c[1]:30s} {c[2]:32s} {A[c]:.2f} {Gc[c]:.2f} {O.get(c, (float("nan"), 0))[0]:.2f} {O.get(c, (0, 0))[1]} {[inv[T[w][c]] for w in who]}')

def ceiling(part):
    fs = sorted(FAM); v = []
    for h in itertools.combinations(fs, 3):
        a = {c: x[0] for c, x in observed(h, lambda a, b: ROLE_D[a]).items()}; o = observed([f for f in fs if f not in h], lambda a, b: ROLE_D[a])
        o = {c: x for c, x in o.items() if c in a}; v.append(q.corr(*vectors(a, o, ID, part)))
    return f'median {np.median(v):+.3f} range {min(v):+.3f} to {max(v):+.3f} over {len(v)} splits'
if __name__ == '__main__': {'coverage': coverage, 'sheet': sheet, 'run': run}[sys.argv[1]]()
