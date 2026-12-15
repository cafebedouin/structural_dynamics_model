"""OQ-390, descriptive: what stays the same when the observer, the author and the reading are swapped? Types are the engine's classification of
model-authored stories, so this locates things to read; it is not evidence about the world."""
import collections, glob, json, os, sys
sys.path.insert(0, 'python/audits'); import oq390_swap_algebra as q
FAM = {'flash': 'flash flash2 flash3 flash_think flash_think2', 'haiku': 'haiku haiku2 haiku3', 'sonnet': 'sonnet sonnet2 sonnet3', 'stealth': 'stealth stealth2 stealth3', 'kimi': 'kimi kimi2', 'nemotron': 'nemotron nemotron_think'}
FAM = {f: [l for l in v.split() if os.path.exists(f'outputs/coherent_a3966e7/pipeline_output.{l}.json')] for f, v in FAM.items()}
D = {l: {x['id']: x for x in json.load(open(f'outputs/coherent_a3966e7/pipeline_output.{l}.json'))['per_constraint']} for v in FAM.values() for l in v}
fam = {l: f for f, v in FAM.items() for l in v}; print('legs', {f: len(v) for f, v in FAM.items()})
seat, allm, n = collections.Counter(), 0, 0
for l, P in D.items():
    for x in P.values():
        if x['id'] not in q.seeds: continue
        n += 1; v = x['perspectives']; m = [k for k, t in v.items() if t == 'mountain']; seat.update(m); allm += len(m) == 4
print(f'\n1. MOUNTAINS BY SEAT, {n} stories: seats that return mountain {dict(seat)}; mountain from all four seats: {allm}')
claim = collections.Counter(); comp = collections.Counter()
for P in D.values():
    for x in P.values():
        if x['id'] in q.seeds and x.get('claimed_type') == 'mountain': claim['claimed'] += 1; claim['any seat agrees'] += 'mountain' in x['perspectives'].values(); comp.update([x['signature']]); claim['has beneficiary'] += bool(x.get('beneficiaries'))
print('   claimed mountain in the story', dict(claim), '\n   signatures of those', dict(comp.most_common(6)))
def share(c, f):
    """mean over author families of the share of that family's stories satisfying f"""
    s = [[f(D[l][c]) for l in v if c in D[l]] for v in FAM.values()]; s = [sum(a) / len(a) for a in s if a]; return sum(s) / len(s) if s else 0, sum(a >= .5 for a in s), len(s)
inv = lambda x: len(set(x['perspectives'].values())) == 1 and 'unknown' not in x['perspectives'].values()
S = {c: share(c, inv) for c in q.seeds}; M = {c: share(c, lambda x: x.get('claimed_type') == 'mountain') for c in q.seeds}
K = collections.defaultdict(list); [K[s['kernel_id']].append(c) for c, s in q.seeds.items()]; sh = lambda c: ' '.join(q.seeds[c]['human_readable'].split())[:120]
print(f"\n2. OBSERVER then AUTHOR: readings looking the same from every seat in at least half of each of >=5 author families: {sum(v[1] >= 5 for v in S.values())} of {len(S)}")
def mode(c):
    t = collections.Counter(next(iter(x['perspectives'].values())) for l in D for x in [D[l].get(c)] if x and inv(x)); return t.most_common(2)
for c in sorted(S, key=lambda c: -S[c][0])[:25]: print(f'   {S[c][0]:.2f} fam {S[c][1]}/{S[c][2]} {mode(c)} {c} :: {sh(c)}')
print('\n3. then READING: contests where every reading passes step 2 at >=4 families:', [k for k, v in K.items() if all(S[c][1] >= 4 for c in v)])
Z = sorted(((sum(S[c][0] for c in v) / len(v), k) for k, v in K.items()), reverse=True)[:8]; print('   nearest', [(round(a, 2), k) for a, k in Z])
print(f"\n4. CLAIMED MOUNTAINS: readings claimed mountain by at least half of stories in >=3 author families: {sum(v[1] >= 3 for v in M.values())}")
for c in sorted(M, key=lambda c: -M[c][0])[:45]:
    if M[c][1] < 3: continue
    sib = [round(M[d][0], 2) for d in K[q.seeds[c]['kernel_id']] if d != c]; print(f'   {M[c][0]:.2f} fam {M[c][1]}/{M[c][2]} siblings {sib} {c} :: {sh(c)}')
print('   contests where every reading is claimed mountain:', [k for k, v in K.items() if all(M[c][1] >= 3 for c in v)])
