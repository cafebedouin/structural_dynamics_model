import json,random,collections,re,glob,os,sys
A='audits/2026-12-15_oq390_commitment_algebra/mountain/'; os.makedirs(A,exist_ok=True)
S=json.load(open('prolog/kernels/rebuild_2026-06-13/never_generated_seeds.json')); K=collections.OrderedDict()
for s in S: K.setdefault(s['kernel_id'],[]).append(s)
five={'eternal_marriage_covenant','waitangi_sovereignty_allocation','us_constitution_1787','quantum_formalism','competence_retention_exercise'}
p=[k for k in K if k not in five]; q=list(p); random.Random(1637).shuffle(q); used=set(q[:20])
conv=['monopoly_rulebook','notability_guidelines','irc_469_material_participation_kernel']
pool=[k for k in p if k not in used and k not in conv and len(K[k])>=3]; random.Random(2112).shuffle(pool)
items=[(k,'seed',[(s['reading_id'],' '.join(s['human_readable'].split())) for s in K[k]]) for k in pool[:12]]+[(k,'conventional',[(s['reading_id'],' '.join(s['human_readable'].split())) for s in K[k]]) for k in conv]
G=collections.defaultdict(list)
for f in sorted(glob.glob('prolog/testsets/*.pl')):
    t=open(f).read(); m=re.search(r"^narrative_ontology:cs_kernel_id\(\s*[^,]+,\s*'?([^')]+)",t,re.M); j='json/'+os.path.basename(f)[:-3]+'.json'
    if m and os.path.exists(j) and m.group(1) not in K:
        d=json.load(open(j)); n=re.split(r'(?<=[.!?])\s+',' '.join(d['commentary'].get('narrative_context','').split())); G[m.group(1)].append((os.path.basename(f)[:-3],d['base_properties'].get('human_readable','')+'. '+' '.join(n[:2])))
live=[k for k in G if len(G[k])>=3]; random.Random(2112).shuffle(live); items+=[(k,'live',G[k]) for k in live[:10]]
random.Random(7).shuffle(items)
json.dump({k:t for k,t,_ in items},open(A+'strata.json','w'),indent=1)
s='''Below are contests. In each, several readings dispute one thing. For each contest find the MOUNTAIN and what has been built on it.
A MOUNTAIN is a fact that (a) no reading in the contest disputes, (b) is the same whoever is looking, and (c) would still hold if every person and institution that enforces, defends or believes it disappeared.
Rules, beliefs, texts having authority, agreements and customs are not mountains. Many contests have NO mountain: say NONE rather than stretch. A trivial fact that does not shape the dispute is also NONE.
For each contest reply with exactly these five lines and nothing else:
CONTEST: <name>
MOUNTAIN: <one sentence, or NONE>
BUILT: <the most important human arrangement standing on it, or at the centre of the dispute if NONE>
PASSED_OFF: <name of the reading that presents something built as if it were a mountain, or NONE>
QUESTION: <one question, not answered by any reading, whose answer would separate at least two of them; end with the record, number or event that would settle it>
Judge from the text and general knowledge. Open no other file, run no search.
'''
for k,_,r in items: s+=f'\n## {k}\n'+''.join(f'- {a}: {b}\n' for a,b in r)
open(A+'prompt.txt','w').write(s); print(len(items),collections.Counter(t for _,t,_ in items),len(s.split())); print([ (k,t) for k,t,_ in items])
